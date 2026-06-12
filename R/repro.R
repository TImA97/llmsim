#' Create a reproducibility bundle
#'
#' Bundle a \code{sim_result} object into a self-contained \code{.tar.gz}
#' archive that can be shared or reloaded later. The archive contains
#' the results data, call arguments, seeds, session info, and the
#' prompt template.
#'
#' @param sim_result A \code{sim_result} object from [llm_simulation()].
#' @param path Path for the output tarball (must end in `.tar.gz`).
#'
#' @return Path to the created tarball, invisibly.
#'
#' @export
repro_pack <- function(sim_result, path) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(path, len = 1)
  if (!grepl("\\.tar\\.gz$", path)) {
    stop("path must end in '.tar.gz'", call. = FALSE)
  }

  meta <- sim_result$metadata

  # Create a staging directory
  tmp <- tempfile(pattern = "repro_pack_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # 1. Save the full sim_result object
  saveRDS(sim_result, file = file.path(tmp, "sim_result.rds"))

  # 2. Write a JSON config with call arguments
  config <- list(
    prompt        = meta$call_args$template,
    items         = meta$call_args$items,
    factors       = meta$call_args$factors,
    models        = meta$call_args$models,
    provider      = meta$call_args$provider,
    host_url      = meta$call_args$host_url,
    system_prompt = meta$call_args$system_prompt,
    temperature   = meta$call_args$temperature,
    n_iter        = meta$call_args$n_iter,
    seed            = meta$call_args$seeds
  )
  jsonlite::write_json(config, file.path(tmp, "config.json"),
                       auto_unbox = TRUE, pretty = TRUE)

  # 3. Write the seed array
  saveRDS(meta$seeds, file = file.path(tmp, "seeds.rds"))

  # 4. Write session info
  utils::capture.output(meta$session_info) -> sess_text
  writeLines(sess_text, con = file.path(tmp, "session_info.txt"))

  # 5. Write the prompt template (if from file, include original)
  writeLines(meta$call_args$template,
             con = file.path(tmp, "prompt_template.txt"))

  # Create the tarball (use relative path so extraction works portably)
  owd <- setwd(tmp)
  on.exit(setwd(owd), add = TRUE)
  utils::tar(tarfile = path, files = ".", compression = "gzip")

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

  # Warn on version mismatch
  stored_ver <- obj$metadata$package_version
  current_ver <- as.character(utils::packageVersion("llmsim"))
  if (stored_ver != current_ver) {
    warning(
      sprintf(
        "Bundle was created with llmsim %s, current version is %s.",
        stored_ver, current_ver
      ),
      call. = FALSE
    )
  }

  obj
}
