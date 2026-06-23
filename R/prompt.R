#' Resolve a prompt template from a string or file path
#'
#' @param prompt A character string, character vector, or path to a
#'   `.md` / `.txt` file.
#'
#' @return A single character string containing the prompt template.
#'
#' @keywords internal
._resolve_prompt <- function(prompt) {
  if (is.character(prompt) && length(prompt) == 1 && file.exists(prompt)) {
    ext <- tools::file_ext(prompt)
    if (ext %in% c("md", "txt")) {
      return(paste(readLines(prompt, warn = FALSE), collapse = "\n"))
    } else {
      warning("This function only supports .md and .txt files. The provided prompt will be interpreted as text.")
    }
  }

  trimws(paste(prompt, collapse = " "))
}

#' Extract placeholder names from a prompt template
#'
#' Returns the unique identifier names inside `{{...}}` markers.
#'
#' @param template A single character string containing `{{placeholder}}` markers.
#'
#' @return A character vector of placeholder names, or `character(0)` if none.
#'
#' @keywords internal
._extract_placeholders <- function(template) {
  full <- unique(regmatches(template, gregexpr("\\{\\{([^}]+)\\}\\}", template))[[1]])
  gsub("\\{\\{(.+)\\}\\}", "\\1", full)
}

#' Fill placeholders in a prompt template
#'
#' Replaces `{{item}}` with the stimulus text and all other placeholders
#' with values from a condition row. Uses `ellmer::interpolate()` for
#' safe, glue-based substitution.
#'
#' @param template A single character string containing `{{placeholder}}` markers.
#' @param item A single character string for the stimulus to rate.
#' @param condition_row A one-row data frame or list whose names match the
#'   placeholder keys in the template.
#'
#' @return A single character string with all placeholders replaced.
#'
#' @keywords internal
._fill_placeholders <- function(template, item, condition_row) {
  envir <- list(item = item)
  envir[names(condition_row)] <- lapply(condition_row, as.character)
  ellmer::interpolate(template, .envir = list2env(envir, parent = emptyenv()))
}


#' Show all prompts resulting from sim_design object
#'
#' @param prompt A single character string containing `{{placeholder}}` markers.
#' @param conditions A data frame of conditions whose names match the placeholder
#'   keys in the prompt template
#'
#' @return The object (invisibly)
#'
#' @keywords internal
._generate_all_prompts <- function(prompt, conditions, items = NULL) {
  all_prompts <- NULL
  for (i in 1:nrow(conditions)) {
    condition <- conditions[i, ]
    if (!is.null(items) && "item_id" %in% names(condition) && !("item" %in% names(condition))) {
      condition$item <- items[condition$item_id]
    }
    all_prompts <- c(
      all_prompts,
      ._fill_placeholders_new(prompt, condition)
    )
  }
  all_prompts
}

#' simplified version of generating prompts
._fill_placeholders_new <- function(template, condition_row) {
  envir <- list()
  envir[names(condition_row)] <- lapply(condition_row, as.character)
  ellmer::interpolate(template, .envir = list2env(envir, parent = emptyenv()))
}
