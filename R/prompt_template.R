#' Resolve a prompt template from a string or file path
#'
#' @param prompt A character string, character vector, or path to a
#'   `.md` / `.txt` file.
#'
#' @return A single character string containing the prompt template, with
#'   leading and trailing whitespace removed (for files and inline text
#'   alike, so a stored prompt resolves to itself again on resume).
#'
#' @noRd
._resolve_prompt <- function(prompt) {
  # A single string ending in .md/.txt without spaces is meant as a file;
  # a missing file is an error rather than becoming the prompt text.
  if (is.character(prompt) && length(prompt) == 1 && !file.exists(prompt) &&
      grepl("\\.(md|txt)$", prompt, ignore.case = TRUE) && !grepl("\\s", prompt)) {
    stop("Prompt file '", prompt, "' does not exist.", call. = FALSE)
  }
  if (is.character(prompt) && length(prompt) == 1 && file.exists(prompt)) {
    ext <- tools::file_ext(prompt)
    if (ext %in% c("md", "txt")) {
      return(trimws(paste(readLines(prompt, warn = FALSE), collapse = "\n")))
    } else {
      warning("This function only supports .md and .txt files. The provided prompt will be interpreted as text.")
    }
  }

  trimws(paste(prompt, collapse = " "))
}

#' Extract placeholder names from a prompt template
#'
#' Returns the unique identifier names inside `{{...}}` markers.
#' Whitespace around the name is trimmed, so `{{ item }}` is recognized
#' as the placeholder `item`. `{{{{` and `}}}}` are left out: they are how
#' 'ellmer' (via 'glue') writes literal double braces, so `{{{{x}}}}`
#' reaches the model as the text `{{x}}` and is no placeholder.
#'
#' @param template A single character string containing `{{placeholder}}` markers.
#'
#' @return A character vector of placeholder names, or `character(0)` if none.
#'
#' @noRd
._extract_placeholders <- function(template) {
  template <- gsub("\\{\\{\\{\\{|\\}\\}\\}\\}", "", template)
  full <- unique(regmatches(template, gregexpr("\\{\\{([^}]+)\\}\\}", template))[[1]])
  unique(trimws(gsub("\\{\\{(.+)\\}\\}", "\\1", full)))
}

#' Fill placeholders in a prompt template
#'
#' Replaces `{{item}}` with the stimulus text and all other placeholders
#' with values from a condition row, with 'glue' and the delimiters of
#' `ellmer::interpolate()`. Unlike `ellmer::interpolate()`, the template is
#' not trimmed: indentation and line breaks reach the model as written.
#'
#' @param template A single character string containing `{{placeholder}}` markers.
#' @param item A single character string for the stimulus to rate.
#' @param condition_row A one-row data frame or list whose names match the
#'   placeholder keys in the template.
#'
#' @return A single character string with all placeholders replaced.
#'
#' @noRd
._fill_placeholders <- function(template, condition_row, item = NULL) {
  envir <- list()
  envir[names(condition_row)] <- lapply(condition_row, ._as_prompt_text)
  if (!is.null(item))
    envir$item <- as.character(item)
  # glue with ellmer's delimiters, as in ellmer::interpolate(), but with
  # .trim = FALSE: glue's default would remove the indentation that all
  # lines after the first share, so the model would not get the prompt as
  # written
  as.character(glue::glue(template, .open = "{{", .close = "}}", .trim = FALSE,
                          .envir = list2env(envir, parent = emptyenv())))
}

#' Convert a value to the text inserted into a prompt
#'
#' Whole numbers are written out in full (`100000`, not `1e+05`); other
#' values use `as.character()`.
#'
#' @param x A vector.
#'
#' @return Character vector.
#'
#' @noRd
._as_prompt_text <- function(x) {
  if (!is.numeric(x)) return(as.character(x))
  out <- as.character(x)
  whole <- !is.na(x) & is.finite(x) & x == round(x)
  out[whole] <- format(x[whole], scientific = FALSE, trim = TRUE)
  out
}

#' Generate all resolved prompts for a set of conditions
#'
#' @param prompt A single character string containing `{{placeholder}}` markers.
#' @param conditions A data frame of conditions whose names match the placeholder
#'   keys in the prompt template
#' @param items Optional character vector of stimuli. Used to resolve
#'   `item_id` indices to actual item text.
#'
#' @return A character vector of resolved prompts, one per condition row.
#'
#' @noRd
._generate_all_prompts <- function(prompt, conditions, items = NULL) {
  n <- nrow(conditions)
  all_prompts <- character(n)
  for (i in seq_len(n)) {
    condition <- conditions[i, , drop = FALSE]
    if (!is.null(items) && "item_id" %in% names(condition) && !("item" %in% names(condition))) {
      condition$item <- items[condition$item_id]
    }
    all_prompts[i] <- ._fill_placeholders(prompt, condition)
  }
  all_prompts
}
