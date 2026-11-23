#' Run a study again from its result
#'
#' Runs a simulation again with the same setup as an earlier result: the
#' same prompt, items, models, system prompts, factors, provider, server
#' address, model settings and response schema. You do not need the
#' original code, only the result, e.g. one loaded with
#' [read_simulation_archive()] or `readRDS()`.
#'
#' Use this to check a study. There are two kinds of check:
#'
#' **Same seeds (`seeds = "same"`).** A seed is a number that fixes the
#' random choices a model makes when it writes an answer. With the original
#' seeds, the re-run repeats the original run as closely as possible. Use
#' this to test whether the results can be reproduced. Answers can still
#' differ, because results can change with other hardware, software
#' versions or model updates. Some providers (e.g. OpenAI, Anthropic) ignore
#' seeds altogether: their calls are sent without a seed (the `seed` column
#' is `NA` and a warning is given), so for these models `seeds = "same"`
#' is not a reproduction test.
#'
#' **New seeds (`seeds = "new"`, the default).** The re-run makes new random
#' choices. Use this to test whether your conclusions hold up with new
#' answers, optionally with more `iterations`.
#'
#' The re-run is a new, separate run and returns its own result. It does not
#' save checkpoints. Only a single run can be re-run; for a combined result
#' (from [combine_simulations()] or [extend_simulation()]) you get an error.
#' A warning is given if the result was made with another version of
#' llmsim or ellmer, and, after the re-run, if a model ran on another
#' server version or with other model files than in the original run (for
#' providers that report these, such as Ollama; see
#' `metadata$endpoints`). Such differences can change the results even
#' when the model and all settings are the same.
#'
#' @details
#' Settings that are not arguments here (retries, waiting times, call
#' order, energy tracking, shortening of long factor levels) are taken from
#' the original run. If the original result had its items removed, the
#' re-run's result has them removed too. The value range in force for the
#' original result is used: the one set during the run together with any
#' applied afterwards with [apply_value_range()] (as in
#' [extend_simulation()]), so the new answers are checked like the
#' existing ones.
#'
#' **API keys and other credentials.** Credentials (API keys, tokens,
#' passwords, authentication headers) are never stored in a result. Pass
#' them again through `...`, or set them as environment variables (e.g.
#' `OPENAI_API_KEY`). Other options passed through `...` in the original run
#' (e.g. `api_args`) are stored and reused.
#'
#' @param sim_result The earlier result: a `sim_result` object from a single
#'   [llm_simulation()] run.
#' @param iterations Optional whole number >= 1: how often each condition is
#'   repeated in the re-run. `NULL` (default) uses the original number. Must
#'   stay at the original number when `seeds = "same"`.
#' @param seeds Which seeds to use: `"new"` (default) for new random seeds,
#'   `"same"` for the seeds of the original run, or a vector of whole
#'   numbers with one seed per call (see `seeds` in [llm_simulation()]). New
#'   seeds are drawn with R's random number generator, so call [set.seed()]
#'   first if the re-run itself should be repeatable.
#' @param items Optional character vector of items (the texts to rate).
#'   `NULL` (default) uses the items stored in the result. Required if the
#'   items were removed from the result (with [remove_items()] or
#'   `strip_items = TRUE`); pass them in the original order, so that
#'   `item_id` means the same item as before.
#' @param verbose `TRUE` or `FALSE`. If `TRUE` (default), a progress bar and
#'   messages are shown.
#' @param ... Further arguments passed to `ellmer::chat()`, e.g. an API key
#'   (see Details). They replace stored options of the same name.
#'
#' @return A `sim_result` object with the result of the re-run.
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
#' @seealso [continue_simulation()] to finish an interrupted run from its
#'   checkpoint (`replicate_simulation()` always starts a complete new run);
#'   [extend_simulation()] to run more and combine it with the original.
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
    # The range in force: set during the run, plus any applied afterwards
    value_range     = ._merge_value_ranges(call_args$value_range,
                                           ._value_range_by_run(sim_result$metadata, 1L)[[1]]),
    seeds           = seeds,
    max_text_length = call_args$max_text_length,
    retry           = retry_options(max_retries  = call_args$max_retries,
                                    backoff_base = call_args$backoff_base,
                                    backoff_max  = call_args$backoff_max),
    ellmer_params   = call_args$ellmer_params,
    delay           = call_args$delay,
    track_energy    = if (is.null(call_args$track_energy)) "auto" else call_args$track_energy,
    call_order      = if (is.null(call_args$call_order)) "grid" else call_args$call_order,
    strip_items     = isTRUE(call_args$strip_items) || is.null(call_args$items),
    verbose         = verbose
  )
  result <- do.call(llm_simulation,
                    c(run_args, ._merge_chat_args(call_args$chat_args, list(...))))
  ._warn_endpoint_changes(._endpoint_table(sim_result$metadata$endpoints),
                          ._endpoint_table(result$metadata$endpoints),
                          "replicate_simulation()")
  result
}
#' Save a result as a simulation archive
#'
#' Saves a result together with everything needed to understand and repeat
#' the study in one compressed file (a `.tar.gz` archive). We call this file
#' a simulation archive. Use it to archive a study, to share it with
#' co-authors or reviewers, or to attach it to a paper.
#'
#' Load the archive again with [read_simulation_archive()], e.g. on another computer.
#' The loaded result can be analyzed as usual or run again with
#' [replicate_simulation()]. The archive can also be opened with any
#' archive program; some files in it are plain text, so people without R
#' can read the setup.
#'
#' **Contents of the archive.**
#' \itemize{
#'   \item `sim_result.rds`: the complete result (data and metadata).
#'   \item `config.json`: all settings of the run as readable text: prompt,
#'     items, factors, models, system prompts, provider, server address,
#'     model settings, iterations, retry settings, a description of the
#'     response schema, and the versions of llmsim and ellmer.
#'   \item `seeds.rds`: the seeds of all calls.
#'   \item `session_info.txt`: R version, operating system and package
#'     versions.
#'   \item `prompt_template.txt`: the prompt template.
#'   \item `response_schema.rds`: the response schema as an R object.
#' }
#' For a combined result, `config.json` describes every run, and there is
#' one `prompt_template_<n>.txt` and `response_schema_<n>.rds` per run.
#'
#' **Private data.** The archive contains the item texts in plain text, unless
#' they were removed with [remove_items()] or `strip_items = TRUE` in
#' [llm_simulation()]. Removing them makes the study harder to repeat, so a
#' warning reminds you that the items must then be shared separately. API
#' keys and other credentials are never stored in a result, so they are not
#' in the archive either.
#'
#' @param sim_result The result to save: a `sim_result` object from
#'   [llm_simulation()], [extend_simulation()] or [combine_simulations()].
#' @param path File name of the archive, ending in `.tar.gz`, e.g.
#'   `"my_study.tar.gz"`.
#'
#' @return `path`, invisibly.
#'
#' @examples
#' # Written to a temporary folder here; use a path of your choice
#' archive_file <- file.path(tempdir(), "my_study.tar.gz")
#' archive_simulation(example_sim, archive_file)
#'
#' # Later, or on another machine
#' loaded <- read_simulation_archive(archive_file)
#'
#' @importFrom utils capture.output
#' @export
archive_simulation <- function(sim_result, path) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(path, len = 1)
  if (!grepl("\\.tar\\.gz$", path)) {
    stop("path must end in '.tar.gz'", call. = FALSE)
  }

  meta <- sim_result$metadata

  is_combined <- "simulation_id" %in% names(sim_result[["data"]])

  # Redacted items: without the items vector the archive cannot reconstruct
  # the design, so make the non-reproducibility explicit instead of silent.
  if (is_combined) {
    n_stripped <- sum(vapply(meta$call_args, function(ca) is.null(ca$items), logical(1)))
    if (n_stripped > 0) {
      warning("Items are redacted in ", n_stripped, " of ", length(meta$call_args),
              " run(s) of this combined result (strip_items / remove_items); ",
              "this archive will not be reproducible without supplying the items separately.",
              call. = FALSE)
    }
  } else if (is.null(meta$call_args$items)) {
    warning("Items are redacted in this result (strip_items / remove_items); ",
            "this archive will not be reproducible without supplying the items separately.",
            call. = FALSE)
  }

  # Create a staging directory
  tmp <- tempfile(pattern = "sim_archive_")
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
    # One block per run, headed by the run's number and simulation_id
    run_ids <- unlist(meta$simulation_ids)
    sess_text <- unlist(lapply(seq_along(meta$session_info), function(i) {
      c(sprintf("== Run %d%s ==", i,
                if (i <= length(run_ids)) paste0(" (", run_ids[[i]], ")") else ""),
        ._render_session_info(meta$session_info[[i]]), "")
    }))
  } else {
    config <- ._run_config(meta$call_args, list(
      package_version = meta$package_version,
      ellmer_version  = meta$ellmer_version,
      start_time      = meta$start_time,
      endpoints       = meta$endpoints
    ))
    sess_text <- ._render_session_info(meta$session_info)
  }
  # The value-range rule in force (run-time range plus later checks), per run for a
  # combined result; open ends are written as null.
  if (!is.null(meta$value_range)) {
    if (is_combined) {
      vr_runs <- ._value_range_by_run(meta, length(meta$call_args))
      for (i in seq_along(config$runs)) {
        if (!is.null(vr_runs[[i]])) {
          config$runs[[i]]$value_range <- ._value_range_json(vr_runs[[i]])
        }
      }
    } else {
      config$value_range <- ._value_range_json(meta$value_range)
    }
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
  archive_path <- path.expand(path)
  if (!grepl("^/", archive_path) && !grepl("^[A-Za-z]:[/\\\\]", archive_path)) {
    archive_path <- file.path(getwd(), path)
  }

  # Create the tarball (use relative path so extraction works portably)
  owd <- setwd(tmp)
  # Restore the working directory before the staging folder is deleted
  # (a folder that is the working directory cannot be removed on Windows)
  on.exit(setwd(owd), add = TRUE, after = FALSE)
  utils::tar(tarfile = archive_path, files = ".", compression = "gzip")

  invisible(path)
}


#' Describe one run for the config.json of a simulation archive
#'
#' Collects the settings of a run in a form that converts to readable JSON:
#' named vectors (per-model `host_url`, named factor levels) become named
#' lists so their names are kept, the response schema is described as a
#' plain list, and the seeds are referred to the archive's `seeds.rds`.
#'
#' @param ca The run's call arguments (`metadata$call_args`).
#' @param provenance Named list of further values to record (versions,
#'   start time, endpoints).
#'
#' @return A named list.
#'
#' @noRd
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
    system_prompt   = keep_names(ca$system_prompt),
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
  # Ranges checked during the run; left out when no range was used, so
  # config.json keeps the shape older archives had.
  if (!is.null(ca$value_range)) config$value_range <- ._value_range_json(ca$value_range)
  c(config, provenance[!vapply(provenance, is.null, logical(1))])
}

#' Load a simulation archive
#'
#' Opens a simulation archive made with [archive_simulation()] and returns the
#' result stored in it. You can then analyze the result as usual, or run
#' the study again with [replicate_simulation()].
#'
#' A warning is given if the archive was made with another version of llmsim
#' than the one you have installed, because results and behavior can
#' differ between versions.
#'
#' Only the stored result (`sim_result.rds`) is loaded. The other files in
#' the archive (settings as text, session information, ...) are for reading;
#' open the archive with any archive program to see them.
#'
#' @param path File name of the archive, ending in `.tar.gz`, e.g.
#'   `"my_study.tar.gz"`.
#'
#' @return The stored result, a `sim_result` object.
#'
#' @examples
#' archive_file <- file.path(tempdir(), "my_study.tar.gz")
#' archive_simulation(example_sim, archive_file)
#' loaded <- read_simulation_archive(archive_file)
#' loaded
#'
#' \dontrun{
#' # Repeat the run with the same seeds (needs the models of the run)
#' same <- replicate_simulation(loaded, seeds = "same")
#' }
#'
#' @export
read_simulation_archive <- function(path) {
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
#' @noRd
._warn_version_mismatch <- function(sim_result) {
  current <- c(llmsim = as.character(utils::packageVersion("llmsim")),
               ellmer = as.character(utils::packageVersion("ellmer")))
  stored <- list(llmsim = sim_result$metadata$package_version,
                 ellmer  = sim_result$metadata$ellmer_version)

  # Stored versions: missing (older results), one version, several (run
  # resumed after an update) or one entry per run (combined results).
  # They are reduced to the distinct versions and compared with the
  # installed one.
  made_with <- list()
  differs <- FALSE
  for (pkg in names(current)) {
    versions <- unique(unlist(stored[[pkg]], use.names = FALSE))
    if (length(versions) == 0) next
    made_with[[pkg]] <- versions
    if (!identical(versions, current[[pkg]])) differs <- TRUE
  }
  if (!differs) return(invisible(NULL))

  pkgs <- names(made_with)
  fmt <- function(fun) {
    paste(vapply(pkgs, function(pkg) paste0(pkg, " ", fun(pkg)), character(1)),
          collapse = " and ")
  }
  warning(
    sprintf(
      "Result was created with %s; installed are %s. Results of new calls may differ.",
      fmt(function(pkg) paste(made_with[[pkg]], collapse = ", ")),
      fmt(function(pkg) current[[pkg]])
    ),
    call. = FALSE
  )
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
#' @noRd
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
