#' Re-run a simulation from a stored result
#'
#' Rebuilds the design from a \code{sim_result} object's metadata and runs
#' [llm_simulation()] again with the same prompt, items, models, factors,
#' provider settings and response schema. The re-run is a fresh run: no
#' \code{checkpoint_dir} is passed.
#'
#' @param sim_result A \code{sim_result} object from [llm_simulation()].
#' @param iterations Integer >= 1. Number of iterations for the re-run.
#'   Defaults to the number of iterations of the original run.
#' @param seeds Either `"new"` (default) to draw fresh seeds, which checks
#'   whether the results hold up under new random draws, or `"same"` to
#'   reuse the original seeds, which repeats the original run as closely as
#'   the provider allows (requires the original number of iterations).
#'   A numeric vector of seeds is also accepted.
#' @param items Optional character vector of stimuli. If `NULL` (default),
#'   the items stored in the result's metadata are used. Required when the
#'   stored items are redacted (see [remove_items()] /
#'   \code{llm_simulation(strip_items = TRUE)}): replication of a stripped
#'   result errors unless the items are supplied here.
#' @param verbose Logical. Show a progress bar during execution. Default `TRUE`.
#' @param ... Additional arguments passed to `ellmer::chat()`, such as API
#'   keys. These are never stored in a result, so they must be supplied again.
#'
#' @return A \code{sim_result} object from the re-run.
#'
#' @examples
#' \dontrun{
#' result <- llm_simulation(design, iterations = 5, provider = "ollama",
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'
#' # Same seeds: does the run reproduce?
#' same <- replicate_simulation(result, seeds = "same")
#' all.equal(result$data$rating, same$data$rating)
#'
#' # New seeds and more iterations: do the conclusions hold?
#' fresh <- replicate_simulation(result, iterations = 10)
#' }
#'
#' @export
replicate_simulation <- function(sim_result, iterations = NULL, seeds = "new",
                                 items = NULL, verbose = TRUE, ...) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertInt(iterations, lower = 1, null.ok = TRUE)
  checkmate::assertCharacter(items, min.len = 1, null.ok = TRUE)
  checkmate::assertLogical(verbose, len = 1)

  is_combined <- "simulation_id" %in% names(sim_result[["data"]])
  if (is_combined) {
    stop("Cannot reproduce a combined sim_result. Please select a specific simulation to reproduce.", call. = FALSE)
  }

  ._warn_version_mismatch(sim_result)

  ## extract model parameters from meta-data
  call_args <- sim_result$metadata$call_args
  if (is.null(iterations)) iterations <- call_args$iterations

  if (is.character(seeds)) {
    seeds <- match.arg(seeds, c("new", "same"))
    if (seeds == "same") {
      if (iterations != call_args$iterations) {
        stop("seeds = \"same\" requires the original number of iterations (",
             call_args$iterations, ").", call. = FALSE)
      }
      seeds <- sim_result$metadata$seeds
    } else {
      seeds <- NULL
    }
  }

  ## items: an explicit override wins; a redacted (NULL) stored vector
  ## requires the user to supply them
  run_items <- if (!is.null(items)) items else call_args$items
  if (is.null(run_items)) {
    stop("Cannot replicate: the stored items are redacted (strip_items / remove_items).",
         " Supply the original stimuli via the items argument.", call. = FALSE)
  }

  ## reconstruct sim_design from stored call arguments
  design <- create_design(
    prompt        = call_args$prompt,
    items         = run_items,
    models        = call_args$models,
    system_prompt = call_args$system_prompt,
    factors       = call_args$factors
  )

  run_args <- list(
    design          = design,
    iterations      = iterations,
    provider        = call_args$provider,
    host_url        = call_args$host_url,
    response_schema = call_args$response_schema,
    seeds           = seeds,
    max_text_length = call_args$max_text_length,
    max_retries     = call_args$max_retries,
    backoff_base    = call_args$backoff_base,
    backoff_max     = call_args$backoff_max,
    ellmer_params   = call_args$ellmer_params,
    delay           = call_args$delay,
    track_energy    = if (is.null(call_args$track_energy)) "auto" else call_args$track_energy,
    call_order      = if (is.null(call_args$call_order)) "grid" else call_args$call_order,
    strip_items     = isTRUE(call_args$strip_items) || is.null(call_args$items),
    verbose         = verbose
  )
  do.call(llm_simulation,
          c(run_args, ._merge_chat_args(call_args$chat_args, list(...))))
}
#' Create a reproducibility bundle
#'
#' Bundle a \code{sim_result} object into a self-contained \code{.tar.gz}
#' archive that can be shared or reloaded later. The archive contains
#' the results data, call arguments (including a human-readable description
#' of the response schema), seeds, session info, and the prompt template.
#'
#' If the items vector has been redacted (see [remove_items()] /
#' \code{llm_simulation(strip_items = TRUE)}), a warning is issued: the
#' bundle can no longer reconstruct the design without the items.
#'
#' @param sim_result A \code{sim_result} object from [llm_simulation()].
#' @param path Path for the output tarball (must end in `.tar.gz`).
#'
#' @return Path to the created tarball, invisibly.
#'
#' @examples
#' \dontrun{
#' result <- llm_simulation(design, iterations = 5, provider = "ollama",
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#' repro_pack(result, "my_study.tar.gz")
#'
#' # Later, or on another machine
#' loaded <- read_repro_pack("my_study.tar.gz")
#' }
#'
#' @importFrom utils capture.output
#' @export
repro_pack <- function(sim_result, path) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(path, len = 1)
  if (!grepl("\\.tar\\.gz$", path)) {
    stop("path must end in '.tar.gz'", call. = FALSE)
  }

  meta <- sim_result$metadata

  is_combined <- "simulation_id" %in% names(sim_result[["data"]])

  # Redacted items: without the items vector the bundle cannot reconstruct
  # the design, so make the non-reproducibility explicit instead of silent.
  if (is_combined) {
    n_stripped <- sum(vapply(meta$call_args, function(ca) is.null(ca$items), logical(1)))
    if (n_stripped > 0) {
      warning("Items are redacted in ", n_stripped, " of ", length(meta$call_args),
              " run(s) of this combined result (strip_items / remove_items); ",
              "this bundle will not be reproducible without supplying the items separately.",
              call. = FALSE)
    }
  } else if (is.null(meta$call_args$items)) {
    warning("Items are redacted in this result (strip_items / remove_items); ",
            "this bundle will not be reproducible without supplying the items separately.",
            call. = FALSE)
  }

  # Create a staging directory
  tmp <- tempfile(pattern = "repro_pack_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # 1. Save the full sim_result object
  saveRDS(sim_result, file = file.path(tmp, "sim_result.rds"))

  # 2. Write a JSON config with call arguments
  if (is_combined) {
    run_at <- function(field, i) {
      x <- meta[[field]]
      if (is.list(x) && !is.data.frame(x) && length(x) >= i) x[[i]] else NULL
    }
    runs <- lapply(seq_along(meta$call_args), function(i) {
      ._run_config(meta$call_args[[i]], list(
        package_version = run_at("package_version", i),
        ellmer_version  = run_at("ellmer_version", i),
        start_time      = run_at("start_time", i),
        endpoints       = run_at("endpoints", i)
      ))
    })
    config <- list(combined = TRUE, n_sims = length(meta$call_args),
                   simulation_ids = meta$simulation_ids, runs = runs)
    # session_info is a list of sessionInfo objects for combined results
    sess_texts <- lapply(meta$session_info, ._render_session_info)
    sess_text  <- unlist(sess_texts, recursive = FALSE)
  } else {
    config <- ._run_config(meta$call_args, list(
      package_version = meta$package_version,
      ellmer_version  = meta$ellmer_version,
      start_time      = meta$start_time,
      endpoints       = meta$endpoints
    ))
    sess_text <- ._render_session_info(meta$session_info)
  }
  jsonlite::write_json(config, file.path(tmp, "config.json"),
                       auto_unbox = TRUE, pretty = TRUE)

  # 3. Write the seed array
  saveRDS(meta$seeds, file = file.path(tmp, "seeds.rds"))

  # 4. Write session info
  writeLines(sess_text, con = file.path(tmp, "session_info.txt"))

  # 5. Write the prompt template
  if (is_combined) {
    for (i in seq_along(meta$call_args)) {
      writeLines(meta$call_args[[i]]$prompt,
                 con = file.path(tmp, paste0("prompt_template_", i, ".txt")))
    }
  } else {
    writeLines(meta$call_args$prompt,
               con = file.path(tmp, "prompt_template.txt"))
  }

  # 6. Save the response schema for standalone reloading
  if (is_combined) {
    for (i in seq_along(meta$call_args)) {
      saveRDS(meta$call_args[[i]]$response_schema,
              file = file.path(tmp, paste0("response_schema_", i, ".rds")))
    }
  } else {
    saveRDS(meta$call_args$response_schema,
            file = file.path(tmp, "response_schema.rds"))
  }

  # Resolve to absolute path before setwd() — relative paths would be written
  # into the temp dir and deleted on cleanup
  bundle_path <- path.expand(path)
  if (!grepl("^/", bundle_path) && !grepl("^[A-Za-z]:[/\\\\]", bundle_path)) {
    bundle_path <- file.path(getwd(), path)
  }

  # Create the tarball (use relative path so extraction works portably)
  owd <- setwd(tmp)
  # Restore the working directory before the staging folder is deleted
  # (a folder that is the working directory cannot be removed on Windows)
  on.exit(setwd(owd), add = TRUE, after = FALSE)
  utils::tar(tarfile = bundle_path, files = ".", compression = "gzip")

  invisible(path)
}


#' Describe one run for the config.json of a reproducibility bundle
#'
#' Collects the settings of a run in a form that converts to readable JSON:
#' named vectors (per-model `host_url`, named factor levels) become named
#' lists so their names are kept, the response schema is described as a
#' plain list, and the seeds are referred to the bundle's `seeds.rds`.
#'
#' @param ca The run's call arguments (`metadata$call_args`).
#' @param provenance Named list of further values to record (versions,
#'   start time, endpoints).
#'
#' @return A named list.
#'
#' @keywords internal
._run_config <- function(ca, provenance = list()) {
  keep_names <- function(x) if (!is.null(names(x)) && is.atomic(x)) as.list(x) else x
  json_safe <- function(x) {
    tryCatch({
      jsonlite::toJSON(x, auto_unbox = TRUE)
      x
    }, error = function(e) paste(deparse(x), collapse = " "))
  }
  config <- list(
    prompt          = ca$prompt,
    items           = ca$items,
    factors         = lapply(ca$factors, keep_names),
    models          = ca$models,
    system_prompt   = ca$system_prompt,
    provider        = ca$provider,
    host_url        = keep_names(ca$host_url),
    ellmer_params   = ca$ellmer_params,
    chat_args       = lapply(ca$chat_args, json_safe),
    iterations      = ca$iterations,
    call_order      = if (is.null(ca$call_order)) "grid" else ca$call_order,
    seeds           = if (is.null(ca$seeds)) "generated, see seeds.rds" else
      "supplied by the user, see seeds.rds",
    max_retries     = ca$max_retries,
    backoff_base    = ca$backoff_base,
    backoff_max     = ca$backoff_max,
    delay           = ca$delay,
    max_text_length = ca$max_text_length,
    track_energy    = ca$track_energy,
    strip_items     = isTRUE(ca$strip_items),
    response_schema = ._describe_response_schema(ca$response_schema)
  )
  c(config, provenance[!vapply(provenance, is.null, logical(1))])
}

#' Read a reproducibility bundle
#'
#' Extract and load a \code{.tar.gz} bundle created by [repro_pack()].
#' Warns if the package version differs from the one used to create
#' the bundle.
#'
#' @param path Path to a \code{.tar.gz} bundle from [repro_pack()].
#'
#' @return A \code{sim_result} object.
#'
#' @examples
#' \dontrun{
#' loaded <- read_repro_pack("my_study.tar.gz")
#' summary(loaded)
#' same <- replicate_simulation(loaded, seeds = "same")
#' }
#'
#' @export
read_repro_pack <- function(path) {
  checkmate::assertFileExists(path)
  if (!grepl("\\.tar\\.gz$", path)) {
    stop("path must end in '.tar.gz'", call. = FALSE)
  }

  # Extract to a temp directory
  tmp <- tempfile(pattern = "repro_unpack_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  utils::untar(path, exdir = tmp)

  # Load the sim_result object
  obj <- readRDS(file.path(tmp, "sim_result.rds"))
  checkmate::assertClass(obj, "sim_result")
  ._warn_version_mismatch(obj)

  obj
}

#' Check if a loaded sim_result object was generated under a different version of llmsim
#'
#' @param sim_result A \code{sim_result} object from [llm_simulation()].
#'
#' @keywords internal
._warn_version_mismatch <- function(sim_result) {
  stored_ver <- sim_result$metadata$package_version
  current_ver <- as.character(utils::packageVersion("llmsim"))
  if (length(stored_ver) == 0) return(invisible(NULL))

  if (is.list(stored_ver)) {
    if (any(vapply(stored_ver, `!=`, logical(1), current_ver))) {
      warning(
        sprintf(
          "Result was created with llmsim versions %s, current version is %s.",
          paste(stored_ver, collapse = ", "), current_ver
        ),
        call. = FALSE
      )
    }
  } else {
    if (stored_ver != current_ver) {
      warning(
        sprintf(
          "Result was created with llmsim %s, current version is %s.",
          stored_ver, current_ver
        ),
        call. = FALSE
      )
    }
  }
}

#' Render a sessionInfo object to its printed text form
#'
#' Explicitly re-asserts the \code{"sessionInfo"} class and calls
#' \code{print()} so that \code{print.sessionInfo()} is always dispatched
#' deterministically (rather than relying on auto-print of a bare object
#' reference), and captures the resulting text.
#'
#' @param si A \code{sessionInfo} object (a list).
#'
#' @return A character vector of the printed session info lines.
#'
#' @keywords internal
._render_session_info <- function(si) {
  capture.output(print(structure(si, class = "sessionInfo")))
}

#' Extract a JSON-serializable description of an ellmer type_object
#'
#' @param schema An ellmer `type_object` (S7 object).
#'
#' @return A named list with `fields` (named list of field names, types,
#'   descriptions) and `required` / `additional_properties` flags.
#'
#' @keywords internal
._describe_response_schema <- function(schema) {
  if (is.null(schema)) {
    return(NULL)
  }

  list(
    fields = lapply(schema@properties, ._describe_type),
    required = schema@required,
    additional_properties = schema@additional_properties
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
#' @keywords internal
._describe_type <- function(type) {
  base <- list(description = type@description, required = type@required)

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
