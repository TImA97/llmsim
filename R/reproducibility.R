#' Re-run a simulation with updated iteration count
#'
#' Extracts the original call arguments from a \code{sim_result} object's
#' metadata and re-runs [llm_simulation()] with a new \code{iterations} value.
#' The re-run is a fresh run: no \code{checkpoint_dir} is passed, and
#' \code{seeds} is reset to \code{NULL} since the original seed length
#' won't match the new design grid.
#'
#' @param sim_result A \code{sim_result} object from [llm_simulation()].
#' @param iterations Integer >= 1. Number of iterations for the re-run.
#' @param items Optional character vector of stimuli. If `NULL` (default),
#'   the items stored in the result's metadata are used. Required when the
#'   stored items are redacted (see [remove_items()] /
#'   \code{llm_simulation(strip_items = TRUE)}): replication of a stripped
#'   result errors unless the items are supplied here.
#' @param verbose Logical. Show a progress bar during execution. Default `TRUE`.
#'
#' @return A \code{sim_result} object from the re-run.
#'
#' @export
replicate_simulation <- function(sim_result, iterations, items = NULL, verbose = TRUE) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertInt(iterations, lower = 1)
  checkmate::assertCharacter(items, min.len = 1, null.ok = TRUE)
  checkmate::assertLogical(verbose, len = 1)

  is_combined <- "simulation_id" %in% names(sim_result[["data"]])
  if (is_combined) {
    stop("Cannot reproduce a combined sim_result. Please select a specific simulation to reproduce.", call. = FALSE)
  }

  ._warn_version_mismatch(sim_result)

  ## extract model parameters from meta-data
  call_args <- sim_result$metadata$call_args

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

  llm_simulation(
    design          = design,
    iterations          = iterations,
    provider        = call_args$provider,
    host_url        = call_args$host_url,
    response_schema = call_args$response_schema,
    seeds           = NULL,
    max_text_length = call_args$max_text_length,
    max_retries     = call_args$max_retries,
    backoff_base    = call_args$backoff_base,
    backoff_max     = call_args$backoff_max,
    ellmer_params   = call_args$ellmer_params,
    delay           = call_args$delay,
    track_energy    = if (is.null(call_args$track_energy)) "auto" else call_args$track_energy,
    verbose         = verbose
  )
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
    config <- list(combined = TRUE, n_sims = length(meta$call_args))
    # session_info is a list of sessionInfo objects for combined results
    sess_texts <- lapply(meta$session_info, ._render_session_info)
    sess_text  <- unlist(sess_texts, recursive = FALSE)
  } else {
    config <- list(
      prompt        = meta$call_args$prompt,
      items         = meta$call_args$items,
      factors       = meta$call_args$factors,
      models        = meta$call_args$models,
      provider      = meta$call_args$provider,
      host_url      = meta$call_args$host_url,
      system_prompt = meta$call_args$system_prompt,
      ellmer_params = meta$call_args$ellmer_params,
      iterations    = meta$call_args$iterations,
      seeds         = meta$call_args$seeds,
      response_schema = ._describe_response_schema(meta$call_args$response_schema)
    )
    sess_text <- ._render_session_info(meta$session_info)
  }
  jsonlite::write_json(config, file.path(tmp, "config.json"),
                       auto_unbox = TRUE, pretty = TRUE)

  # 3. Write the seed array
  saveRDS(meta$seeds, file = file.path(tmp, "seeds.rds"))

  # 4. Write session info
  writeLines(sess_text, con = file.path(tmp, "session_info.txt"))

  # 5. Write the prompt template (if from file, include original)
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
  on.exit(setwd(owd), add = TRUE)
  utils::tar(tarfile = bundle_path, files = ".", compression = "gzip")

  invisible(path)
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

  fields <- lapply(schema@properties, function(fld) {
    list(
      type = fld@type,
      description = fld@description,
      required = fld@required
    )
  })

  list(
    fields = fields,
    required = schema@required,
    additional_properties = schema@additional_properties
  )
}
