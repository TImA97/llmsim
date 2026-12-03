#' Create a study design
#'
#' Describes *what* your study sends to the language models: the prompt, the
#' items to be rated, the experimental factors, the models and the system
#' prompts. Pass the result to [llm_simulation()], which decides *how* the
#' study is run (number of repetitions, provider, saving progress, ...).
#'
#' The design crosses all its parts: every item is combined with every
#' factor level, every system prompt and every model. Each combination is
#' one *condition*. The list of all conditions is the *condition grid*,
#' stored in `design$design`. Check the design with `print()`,
#' [show_prompts()] or [expand_design()] before you start a run.
#'
#' @param prompt The prompt template: the text sent to the model, with
#'   placeholders in double curly braces, e.g.
#'   `"Rate {{item}} on a scale from 1 to 5."`. It can be given as:
#'   - one piece of text,
#'   - a vector of text, which is joined into one text with spaces,
#'   - the path to a `.md` or `.txt` file that contains the template.
#'
#'   **Placeholders.** `{{item}}` is replaced by each item. `{{model}}` and
#'   `{{system_prompt}}` are replaced by the model name and system prompt of
#'   the condition. Every other placeholder, e.g. `{{style}}`, needs a factor
#'   of the same name in `factors`. Single braces are sent as they are (e.g.
#'   a JSON example such as `{"rating": 5}`); for literal double braces,
#'   write four: `{{{{x}}}}` reaches the model as `{{x}}`.
#' @param items The stimuli to be rated, as a vector of text, e.g.
#'   `c("a sunny day", "a traffic jam")`. Each item is put into the prompt
#'   in place of `{{item}}`.
#' @param models The names of the models to use, as a vector of text, e.g.
#'   `c("llama3.1:8b", "gemma3:4b")`. To use models from several providers,
#'   put the provider in front of the name, e.g. `"openai/gpt-4.1-nano"`
#'   (see the `provider` argument of [llm_simulation()]).
#' @param system_prompt One or more system prompts, as a vector of text. A
#'   system prompt is a general instruction that the model receives before
#'   the actual prompt, e.g. `"You are a careful rater."`. Several system
#'   prompts are treated like a factor: every condition is run with each of
#'   them. Placeholders are not filled in system prompts. Long system
#'   prompts are shortened to labels in the result (see `max_text_length`
#'   in [llm_simulation()]); naming them gives readable labels, e.g.
#'   `c(neutral = "", expert = "You are an experienced rater ...")`. An
#'   empty system prompt (`""`) is sent as an empty system message; whether
#'   that changes the model's input depends on the model's chat template
#'   (e.g. in 'Ollama', some templates leave an empty system message out,
#'   others turn it into an empty turn).
#' @param factors The experimental factors, as a named list. Default
#'   `list()` (no factors). Each name is a placeholder in the prompt, and
#'   each value is a vector with the levels (versions) of that factor, e.g.
#'   `list(style = c("formal", "casual"))` fills `{{style}}` once with
#'   `"formal"` and once with `"casual"`.
#'
#'   **Labels for long levels.** You can name the levels, e.g.
#'   `list(example = c(none = "", long = "Example: a holiday is rated 5."))`.
#'   [llm_simulation()] uses these names as short labels when the levels are
#'   too long to store in every row of the result (see its
#'   `max_text_length` argument).
#'
#'   **Rules.** The levels of a factor must all be different. Factor names
#'   must differ from the built-in columns of the design and the result:
#'   `item`, `condition_id`, `simulation_id`, `model`, `system_prompt`,
#'   `temperature`, `item_id`, `iteration`, `number_of_retries`,
#'   `iteration_start_time`, `duration_ms`, `tokens_in`, `tokens_out`,
#'   `cost_usd`, `energy_kwh_share`, `failure_reason`, `failure_response` and
#'   `seed`. In particular, `temperature` cannot be a factor or a
#'   placeholder; set it with the `ellmer_params` argument of
#'   [llm_simulation()].
#'
#' @return A `sim_design` object, a list with two parts:
#'   - `design`: the condition grid, a data frame with one row per
#'     condition. Columns: `condition_id` (row number), `item_id` (the
#'     position of the item in `items`), `system_prompt`, one column per
#'     factor, and `model`.
#'   - `metadata`: the prompt template, items, models, system prompts,
#'     factors and the labels of the factor levels.
#'
#' @section Checks:
#' `create_design()` stops with an error only if the prompt uses a
#' placeholder that is not defined (or the inputs are invalid, e.g. a factor
#' with duplicated levels).
#'
#' It gives a warning, and still returns the design, if
#' - the prompt has no `{{item}}` (all items would get the same prompt);
#' - a factor is not used in the prompt (its levels would give identical
#'   prompts);
#' - a system prompt contains `{{...}}` (placeholders are not filled there);
#' - items, models or system prompts contain duplicates;
#' - a filled prompt contains two or more spaces in a row. This often comes
#'   from an empty factor level, e.g. `"Rate {{example}} this"` with
#'   `example = ""`; put the space into the level instead:
#'   `"Rate {{example}}this"` with `example = c("", "carefully ")`. Only
#'   spaces between two words count: line breaks, indentation at the start
#'   of a line and spaces at the end of a line do not.
#'
#' @examples
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
#'   items = c("Item A", "Item B", "Item C"),
#'   models = c("llama3.1:8b", "gemma3:4b"),
#'   system_prompt = "You are a helpful rater.",
#'   factors = list(style = c("formal", "casual"))
#' )
#' print(design)
#' show_prompts(design)
#'
#' @export
create_design <- function(prompt, items, models, system_prompt, factors = list()) {
  prompt <- ._resolve_prompt(prompt)

  # Validate design-level inputs
  ._validate_design_inputs(prompt, items, models, system_prompt, factors)

  design <- ._build_simulation_design(prompt, items, models, system_prompt, factors)
  ._check_prompt_whitespace(design)
  design
}

#' Warn about repeated spaces in the filled prompts
#'
#' Two or more spaces or tabs in a row in a filled prompt usually come from
#' an empty factor level or a level that starts or ends with a space (e.g.
#' `"Rate {{example}} this item"` with `example = ""`). Only runs between
#' two other characters on the same line count, so paragraphs, indented
#' lines (e.g. a JSON example) and spaces at the end of a line are fine. Each combination of item
#' and factor levels is filled once; models and system prompts only when
#' the prompt contains `{{model}}` or `{{system_prompt}}`.
#'
#' @param design A `sim_design` object.
#'
#' @return `invisible(NULL)`; a warning naming the number of affected
#'   prompts, the first one, and the values that are empty or start or end
#'   with a space.
#'
#' @noRd
._check_prompt_whitespace <- function(design) {
  meta <- design[["metadata"]]
  grid <- design[["design"]]
  # {{model}} and {{system_prompt}} are filled as well when the prompt uses them
  used <- intersect(c("model", "system_prompt"), ._extract_placeholders(meta$prompt))
  cols <- intersect(c("item_id", names(meta$factors), used), names(grid))
  combos <- unique(grid[, cols, drop = FALSE])
  prompts <- ._generate_all_prompts(meta$prompt, combos, items = meta$items)
  # Runs between two other characters only: not indentation at the start
  # of a line, not spaces before a line break
  pattern <- "(?<=\\S)[ \t]{2,}(?=\\S)"
  bad <- grepl(pattern, prompts, perl = TRUE)
  if (!any(bad)) return(invisible(NULL))

  # Text around the first run of spaces, with the spaces kept
  first <- prompts[which(bad)[1]]
  pos <- regexpr(pattern, first, perl = TRUE)
  from <- max(1L, pos - 25L)
  to <- min(nchar(first), pos + attr(pos, "match.length") + 25L)
  excerpt <- gsub("\n", " ", substr(first, from, to))
  excerpt <- paste0(if (from > 1) "..." else "", excerpt,
                    if (to < nchar(first)) "..." else "")

  # Values that produce such runs when filled in next to a space
  edge <- "^$|^[ \t]|[ \t]$"
  suspects <- character()
  for (nm in names(meta$factors)) {
    lv <- as.character(meta$factors[[nm]])
    hit <- unique(lv[grepl(edge, lv)])
    if (length(hit)) suspects <- c(suspects, paste0(nm, " = \"", hit, "\""))
  }
  n_items <- sum(grepl(edge, as.character(meta$items)))
  if (n_items > 0) suspects <- c(suspects, paste0(n_items, " item(s)"))

  warning(sum(bad), " of ", length(prompts), " prompts contain two or more ",
          "spaces in a row, e.g. \"", excerpt, "\".",
          if (length(suspects)) paste0(" Empty or starting/ending with a space: ",
                                       paste(suspects, collapse = ", "), "."),
          " Check the prompts with show_prompts(design).", call. = FALSE)
  invisible(NULL)
}

#' Validate sim_design inputs
#'
#' Checks that the prompt template, items, models, system prompts, and
#' factors are well-formed before building the design grid.
#'
#' @param template A resolved prompt template string.
#' @param items Character vector of stimuli.
#' @param models Character vector of model names.
#' @param system_prompt Character vector of system prompts.
#' @param factors Named list of factor levels.
#'
#' @return `invisible(NULL)` on success; raises an error on invalid input.
#'
#' @noRd
._validate_design_inputs <- function(template,
                                     items,
                                     models,
                                     system_prompt,
                                     factors) {
  checkmate::assertCharacter(template, min.len = 1, any.missing = FALSE)
  checkmate::assertCharacter(items, min.len = 1, any.missing = FALSE)
  checkmate::assertList(factors, min.len = 0, names = "unique")
  checkmate::assertCharacter(models, min.len = 1, any.missing = FALSE)
  checkmate::assertCharacter(system_prompt, min.len = 1, any.missing = FALSE)
  sp_names <- names(system_prompt)
  if (!is.null(sp_names) && (any(!nzchar(sp_names)) || anyDuplicated(sp_names))) {
    stop("system_prompt names must be unique and non-empty: name all ",
         "system prompts or none.", call. = FALSE)
  }
  ._check_reserved_keys(factors)
  ._check_placeholders(template, factors)

  # Every factor needs at least one level, none of them missing, and a name
  # that works as a {{placeholder}} (a syntactic R name such as example or
  # scale_max; spaces and dashes are not possible)
  for (nm in names(factors)) {
    if (!identical(make.names(nm), nm)) {
      stop("The factor name '", nm, "' cannot be used as a {{placeholder}}: use ",
           "letters, digits, '.' and '_' only, starting with a letter, e.g. '",
           make.names(nm), "'.", call. = FALSE)
    }
    if (length(factors[[nm]]) == 0) {
      stop("The factor '", nm, "' has no levels. Give at least one level.",
           call. = FALSE)
    }
    if (anyNA(factors[[nm]])) {
      stop("The factor '", nm, "' has a missing (NA) level. Use \"\" for an empty ",
           "level, e.g. a condition without example.", call. = FALSE)
    }
  }

  # Level names become the labels of long levels in the result, so they
  # must tell the levels apart: all levels named, uniquely, or none
  for (nm in names(factors)) {
    lv_names <- names(factors[[nm]])
    if (!is.null(lv_names) && (any(!nzchar(lv_names)) || anyDuplicated(lv_names))) {
      stop("The level names of factor '", nm, "' must be unique and non-empty: ",
           "name all levels or none.", call. = FALSE)
    }
  }

  # Factor levels must be unique within each factor. Duplicated levels would
  # collapse onto the first match during slimming (match(value, levels)) while
  # factor_labels assigns distinct IDs, producing inconsistent result rows.
  for (nm in names(factors)) {
    lv <- factors[[nm]]
    dups <- lv[duplicated(lv)]
    if (length(dups) > 0) {
      stop(sprintf(
        "Factor '%s' contains duplicated levels: %s. Levels must be unique.",
        nm, paste(dups, collapse = ", ")
      ), call. = FALSE)
    }
  }

  # Without {{item}} every item gets the same prompt.
  if (!"item" %in% ._extract_placeholders(template)) {
    warning("The prompt does not contain {{item}}, so all items receive the ",
            "same prompt.", call. = FALSE)
  }

  # A factor that the prompt never uses produces identical prompts for all
  # of its levels, i.e. repeated conditions rather than different ones.
  unused <- setdiff(names(factors), ._extract_placeholders(template))
  if (length(unused) > 0) {
    warning("Factor(s) ", paste(unused, collapse = ", "), " do not appear as ",
            "{{placeholder}} in the prompt. Their levels produce identical ",
            "prompts, so the conditions only repeat each other.", call. = FALSE)
  }

  # Placeholders are filled in the prompt only, never in system prompts.
  sys_placeholders <- unique(unlist(lapply(system_prompt, ._extract_placeholders)))
  if (length(sys_placeholders) > 0) {
    warning("system_prompt contains {{", paste(sys_placeholders, collapse = "}}, {{"),
            "}}. Placeholders are only filled in the prompt; system prompts are ",
            "sent as written. To vary the system prompt, pass several system ",
            "prompts as a vector.", call. = FALSE)
  }

  for (arg in c("items", "models", "system_prompt")) {
    values <- get(arg)
    if (anyDuplicated(values)) {
      warning(arg, " contains duplicated values: ",
              paste(unique(values[duplicated(values)]), collapse = ", "),
              ". Each duplicate is run as a separate entry",
              if (arg != "items") paste0(", but in the result its rows cannot be ",
                                         "told apart from those of the first one ",
                                         "(they share its label)"),
              ".", call. = FALSE)
    }
  }

  invisible(NULL)
}

#' Construct a sim_design object (internal)
#'
#' @param prompt A resolved prompt template string.
#' @param items Character vector of stimuli to rate.
#' @param models A character vector of model names.
#' @param system_prompt A character vector of system prompts.
#' @param factors A named list of factor levels.
#'
#' @return A sim_design S3 object
#'
#' @noRd
._build_simulation_design <- function(prompt, items, models, system_prompt, factors) {
  design_grid <- ._build_condition_grid(items, models, system_prompt, factors)

  # Pre-generate factor labels at design time so print() and slimming share
  # the same authoritative source. Uses provided names when available,
  # falls back to generated IDs.
  factor_labels <- list()
  for (nm in names(factors)) {
    fac_vec <- factors[[nm]]
    if (!is.null(names(fac_vec)) && all(nzchar(names(fac_vec)))) {
      factor_labels[[nm]] <- names(fac_vec)
    } else {
      factor_labels[[nm]] <- paste0(nm, "_", seq_along(fac_vec))
    }
  }

  structure(
    list(
      design = design_grid,
      metadata = list(
        prompt            = prompt,
        items             = items,
        models            = models,
        system_prompt     = system_prompt,
        factors           = factors,
        factor_labels    = factor_labels
      )
    ),
    class = "sim_design"
  )
}

#' Show the condition grid with item texts and prompts
#'
#' Returns the conditions of a design as a table that is easy to read: the
#' condition grid (`design$design`) plus the text of each item and,
#' optionally, the complete prompt the model will receive. Use it to check
#' a design before running it, or to look up what an `item_id` stands for.
#'
#' @param design A study design, created with [create_design()].
#' @param include_prompts `TRUE` or `FALSE`. With `TRUE` (default), a column
#'   `filled_prompt` is added with the complete prompt, i.e. the template
#'   with all placeholders filled in.
#' @param labels `TRUE` or `FALSE`. With `FALSE` (default), the system
#'   prompt and factor columns hold the full texts. With `TRUE`, they show
#'   the values as they will appear in the result of [llm_simulation()]:
#'   a factor with a level longer than `max_text_length` characters shows
#'   the labels of its levels (their names, or e.g. `example_1`), and long
#'   system prompts are shown the same way (their names, or
#'   `system_prompt_1`, ...). Short texts and numbers stay as they are, and
#'   the columns are R factors in the order of the design, as in the
#'   result. This makes long designs easier to read, e.g. with `View()`.
#'   `item_text` and `filled_prompt` always hold the full texts.
#' @param max_text_length Only used with `labels = TRUE`: the
#'   `max_text_length` of the run, a number of `0` or more. Default `20`,
#'   the default of [llm_simulation()]. `0` keeps all full texts.
#'
#' @return A data frame with one row per condition. It has the columns of
#'   the condition grid (`condition_id`, `item_id`, `system_prompt`, one
#'   column per factor, `model`), plus `item_text` and, if requested,
#'   `filled_prompt`.
#'
#' @examples
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5. {{example}}",
#'   items = c("happy day", "dark cloud"),
#'   models = c("llama3"),
#'   system_prompt = "You are a helpful assistant.",
#'   factors = list(example = c("", "Examples: vacation is 5."))
#' )
#' expand_design(design)
#'
#' # Labels instead of long texts, without the prompts: a compact overview
#' expand_design(design, labels = TRUE, include_prompts = FALSE)
#'
#' @export
expand_design <- function(design, include_prompts = TRUE, labels = FALSE,
                          max_text_length = 20) {
  checkmate::assertClass(design, "sim_design")
  checkmate::assertFlag(include_prompts)
  checkmate::assertFlag(labels)
  checkmate::assertNumber(max_text_length, lower = 0)

  meta <- design$metadata
  df <- design$design
  df$item_text <- meta$items[df$item_id]

  # The prompts are filled from the full texts, before any labeling
  if (include_prompts) {
    df$filled_prompt <- ._generate_all_prompts(meta$prompt, df, meta$items)
  }

  # Same two steps as at the end of llm_simulation(), so the labeled
  # columns are exactly those of the result
  if (labels) {
    slim <- ._slim_factor_levels(df, meta$factors, meta$factor_labels,
                                 max_text_length, system_prompt = meta$system_prompt)
    df <- ._as_design_factors(slim$result_df, models = meta$models,
                              system_prompt = meta$system_prompt,
                              factors = meta$factors,
                              factor_mappings = slim$factor_mappings)
  }

  df
}

#' Save the conditions of a design as a CSV file
#'
#' Writes the table from [expand_design()] to a CSV file, which you can open
#' in a spreadsheet program, e.g. to check the prompts or to share the
#' design with others.
#'
#' @param design A study design, created with [create_design()].
#' @param path Where to save the file, as text, e.g. `"my_design.csv"`. An
#'   existing file is overwritten.
#' @param include_prompts `TRUE` or `FALSE`. With `TRUE` (default), the file
#'   contains a column `filled_prompt` with the complete prompt of each
#'   condition.
#' @inheritParams expand_design
#'
#' @return The `path`, invisibly (it is not printed).
#'
#' @examples
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5.",
#'   items = c("happy day", "dark cloud"),
#'   models = c("llama3"),
#'   system_prompt = "You are a helpful assistant."
#' )
#' # Written to a temporary folder here; use a path of your choice
#' path <- write_design_csv(design, path = file.path(tempdir(), "my_design.csv"))
#' read.csv(path)
#'
#' @importFrom utils write.csv
#' @export
write_design_csv <- function(design, path, include_prompts = TRUE,
                             labels = FALSE, max_text_length = 20) {
  checkmate::assertCharacter(path, len = 1, any.missing = FALSE)

  df <- expand_design(design, include_prompts = include_prompts,
                      labels = labels, max_text_length = max_text_length)
  write.csv(df, path, row.names = FALSE)

  invisible(path)
}


#' Print an overview of a study design
#'
#' Shows the number of conditions, the models, the number of items and
#' system prompts, and the levels of each factor. Factor levels are shown
#' as they will appear in the result of [llm_simulation()] (with its default
#' `max_text_length = 20`): their texts if all levels of the factor are at
#' most 20 characters long, otherwise their labels (the names you gave them,
#' or the factor name plus a number, e.g. `example_1`). Levels longer than
#' 25 characters are shortened.
#'
#' @param x A study design, created with [create_design()].
#' @param max_labels How many levels to show per factor at most: a whole
#'   number of 0 or more. Default `10`. If a factor has more levels, the
#'   first `max_labels` are shown, followed by `...`; with `0`, only the
#'   number of levels is shown.
#' @param ... Not used.
#'
#' @return The design, invisibly (it is not printed again).
#'
#' @examples
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
#'   items = c("Item A", "Item B"),
#'   models = "llama3.1:8b",
#'   system_prompt = "You are a helpful rater.",
#'   factors = list(style = c(formal = "formal", casual = "casual"))
#' )
#' design
#' print(design, max_labels = 1)
#'
#' @export
print.sim_design <- function(x, max_labels = 10, ...) {
  checkmate::assertCount(max_labels)
  design <- x[["design"]]
  meta <- x[["metadata"]]

  n_rows <- nrow(design)

  cat("sim_design object\n")
  summary_lines <- list(
    c("Number of conditions", n_rows),
    c("Models", paste(meta$models, collapse = ", ")),
    c("Items", length(meta$items)),
    c("System Prompts", if (length(meta$system_prompt) > 1) {
      paste0(length(meta$system_prompt), " (",
             paste(._system_prompt_labels(meta$system_prompt), collapse = ", "), ")")
    } else {
      length(meta$system_prompt)
    })
  )
  fields <- stats::setNames(lapply(summary_lines, `[`, 2),
                            vapply(summary_lines, `[`, character(1), 1))
  ._print_fields(fields, width = nchar("Number of conditions"))

  # The levels as they will appear in the result: their texts if all are
  # at most 20 characters long (the default max_text_length of
  # llm_simulation()), otherwise their labels
  levels <- lapply(names(meta$factors), function(nm) {
    lv <- as.character(meta$factors[[nm]])
    if (any(nchar(lv) > 20)) meta$factor_labels[[nm]] else lv
  })
  names(levels) <- names(meta$factors)
  if (length(levels) > 0) {
    cat("  Factors:\n")
    for (line in ._factor_lines(levels, max_labels = max_labels)) cat(line, "\n", sep = "")
  }

  invisible(x)
}

#' Show the prompts of a study design
#'
#' Fills the prompt template for every condition of a design, so you can
#' read the exact text the models will receive before you start a run. The
#' system prompts are sent separately and are not shown here (unless the
#' template itself contains `{{system_prompt}}`).
#'
#' @param x A study design, created with [create_design()].
#' @param ... Not used.
#'
#' @return A vector of text with one filled prompt per condition, in the
#'   order of the rows of `design$design`. The design itself is not
#'   changed.
#'
#' @examples
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5. {{example}}",
#'   items = c("happy day", "dark cloud"),
#'   models = "llama3.1:8b",
#'   system_prompt = "",
#'   factors = list(example = c(none = "", anchor = "Examples: vacation is 5."))
#' )
#' show_prompts(design)
#'
#' @export
show_prompts <- function(x, ...) {
  UseMethod("show_prompts")
}

#' @rdname show_prompts
#'
#' @export
show_prompts.sim_design <- function(x, ...) {
  ._generate_all_prompts(x[["metadata"]]$prompt, x[["design"]],
                         items = x[["metadata"]]$items)
}

#' Get parts of a study design with `$`
#'
#' `design$design` returns the condition grid and `design$metadata` the
#' list of settings. Any other name is looked up in this order:
#' - a column of the condition grid, e.g. `design$model` (one value per
#'   condition),
#' - otherwise a part of the settings, e.g. `design$models`,
#'   `design$items`, `design$prompt` or `design$factors`.
#'
#' Note the difference: `design$model` has one entry per condition, while
#' `design$models` lists each model once.
#'
#' @param x A study design, created with [create_design()].
#' @param name The name of a column or setting.
#'
#' @return The column or setting, or `NULL` if neither exists.
#'
#' @examples
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
#'   items = c("Item A", "Item B"),
#'   models = "llama3.1:8b",
#'   system_prompt = "You are a helpful rater.",
#'   factors = list(style = c(formal = "formal", casual = "casual"))
#' )
#' design$design     # the condition grid
#' design$metadata$items
#' design$model      # a column of the grid
#'
#' @export
`$.sim_design` <- function(x, name) {
  if (identical(name, "design")) return(x[["design"]])
  if (identical(name, "metadata")) return(x[["metadata"]])

  if (name %in% names(x[["design"]])) {
    return(x[["design"]][[name]])
  }
  x[["metadata"]][[name]]
}

#' Build a condition grid from experimental factors and models
#'
#' Crosses the items, system prompts, factor levels and model names into a
#' data frame where each row is one unique condition. Items vary fastest and
#' models slowest.
#' @param items Character vector of stimuli to rate. Each item is
#'   substituted for `item` in the prompt during the simulation loop.
#' @param models A character vector of model names.
#' @param system_prompt A character vector of one or more system prompts.
#' @param factors A named list where each name is a placeholder and each
#'   value is a character vector of levels.
#'
#' @return A data frame with one row per condition, including `condition_id`,
#'   `model`, `system_prompt`, and `item_id` (integer index into
#'   the items vector) columns.
#'
#' @noRd
._build_condition_grid <- function(items, models, system_prompt, factors) {
  all_factors <- c(
    list(
      item_id = seq_along(items),
      system_prompt = system_prompt
    ),
    factors,
    list(model = models) # models should be the last factor in the resulting grid
  )
  design_matrix <- expand.grid(all_factors, stringsAsFactors = FALSE)
  cbind(
    condition_id = seq_len(nrow(design_matrix)),
    design_matrix
  )
}

#' Expand a base condition grid by replicating each row for multiple iterations.
#'
#' Takes a condition grid (as produced by `._build_condition_grid()`) and
#' duplicates each row `iterations` times, inserting an `iteration` column as
#' the second column (right after `condition_id`).
#'
#' @param base_grid A data frame with a `condition_id` column as the first
#'   column, followed by condition columns.
#' @param iterations Integer >= 1. Number of iterations per condition.
#'
#' @return A data frame with `nrow(base_grid) * iterations` rows. The
#'   `iteration` column is inserted as the second column.
#'
#' @noRd
._extend_grid_with_iterations <- function(base_grid, iterations) {
  reps <- rep(1:nrow(base_grid), each = iterations)
  out  <- base_grid[reps, , drop = FALSE]
  # Reset row names
  rownames(out) <- NULL
  # Insert iteration column after condition_id
  cbind(out[, 1, drop = FALSE],
        iteration = rep(seq_len(iterations), times = nrow(base_grid)),
        out[, -1, drop = FALSE]
  )
}




#' Labels of the system prompts
#'
#' The names of `system_prompt` if all are named, otherwise
#' `system_prompt_1`, `system_prompt_2`, ... . Used for slimming long system
#' prompts in the result and for `print()` of a design.
#'
#' @param system_prompt Character vector of system prompts.
#'
#' @return Character vector of labels, one per system prompt.
#'
#' @noRd
._system_prompt_labels <- function(system_prompt) {
  nms <- names(system_prompt)
  if (!is.null(nms) && all(nzchar(nms))) {
    nms
  } else {
    paste0("system_prompt_", seq_along(system_prompt))
  }
}

#' Replace long factor levels with short IDs to slim result rows
#'
#' Uses the pre-generated factor labels from the design metadata as the
#' authoritative source for IDs. If any level of a factor is longer than
#' \code{max_text_length} characters, all levels of that factor are replaced
#' by their labels (the names of the levels, or IDs such as
#' \code{example_1}). System prompts are treated the same way, with the
#' labels from `._system_prompt_labels()`; their mapping is stored under
#' `system_prompt`.
#'
#' @param result_df The results data frame from the simulation loop.
#' @param factors The named list of experimental factors passed to
#'   \code{llm_simulation()}.
#' @param factor_labels Named list of pre-generated factor labels from
#'   \code{sim_design$metadata$factor_labels}.
#' @param max_text_length Integer. A factor is slimmed if any of its levels
#'   is longer than this many characters. Set to \code{NULL} (or \code{0}) to
#'   disable.
#' @param system_prompt Character vector of the design's system prompts, or
#'   `NULL`. Slimmed under the same rule; a mapping entry `system_prompt` is
#'   only added when they are slimmed.
#'
#' @return A list with \code{result_df} (the slimmed data frame) and
#'   \code{factor_mappings} (named list of data frames with `id` and `level` columns
#'   for every factor in the intersection of factors and result_df columns,
#'   plus `system_prompt` when the system prompts were slimmed).
#'
#' @noRd
._slim_factor_levels <- function(result_df, factors, factor_labels, max_text_length = 20,
                                 system_prompt = NULL) {
  if (is.null(max_text_length) || max_text_length <= 0 || nrow(result_df) == 0) {
    return(list(result_df = result_df, factor_mappings = list()))
  }

  mappings <- list()

  for (fac_name in intersect(names(factors), names(result_df))) {
    # Use the original factor-level order (same order as factor_labels) rather
    # than unique(result_df[...]) whose order depends on row appearance.
    levels <- as.character(factors[[fac_name]])
    ids <- factor_labels[[fac_name]]

    # Factors with short levels keep their values (and type, e.g. numeric);
    # their mapping simply lists each level as its own ID.
    needs_slim <- any(nchar(levels, type = "chars") > max_text_length)
    if (needs_slim) {
      result_df[[fac_name]] <- ids[match(result_df[[fac_name]], levels)]
    } else {
      ids <- levels
    }

    mappings[[fac_name]] <- data.frame(id = ids, level = levels,
                                       stringsAsFactors = FALSE)
  }

  # System prompts: same rule; only recorded when slimmed, since unslimmed
  # system prompts keep their full text in the result
  if (!is.null(system_prompt) && "system_prompt" %in% names(result_df) &&
      any(nchar(system_prompt, type = "chars") > max_text_length)) {
    texts <- unname(system_prompt)
    ids <- ._system_prompt_labels(system_prompt)
    # Rows only carry the text, so duplicated system prompts share the
    # label of their first occurrence (as unshortened ones share their text)
    first <- !duplicated(texts)
    texts <- texts[first]
    ids <- ids[first]
    result_df$system_prompt <- ids[match(result_df$system_prompt, texts)]
    mappings$system_prompt <- data.frame(id = ids, level = texts,
                                         stringsAsFactors = FALSE)
  }

  list(result_df = result_df, factor_mappings = mappings)
}

#' Turn the design columns of a result into factors in design order
#'
#' `model`, `system_prompt` and every design factor become factors whose
#' levels follow the order given in the design (labels for slimmed
#' columns). A design factor whose levels are all numbers stays numeric.
#' Levels come from the design, so a level without rows (e.g. a model whose
#' calls all failed) is kept.
#'
#' @param result_df The results data frame, after `._slim_factor_levels()`.
#' @param models,system_prompt,factors The design's models, system prompts
#'   and factors.
#' @param factor_mappings The mappings returned by `._slim_factor_levels()`.
#'
#' @return `result_df` with the design columns as factors.
#'
#' @noRd
._as_design_factors <- function(result_df, models, system_prompt, factors,
                                factor_mappings) {
  to_factor <- function(df, col, levels) {
    if (!col %in% names(df)) return(df)
    values <- as.character(df[[col]])
    levels <- unique(c(as.character(levels), setdiff(unique(values), c(levels, NA))))
    df[[col]] <- factor(values, levels = levels)
    df
  }
  result_df <- to_factor(result_df, "model", models)
  sp_levels <- if (!is.null(factor_mappings$system_prompt)) {
    factor_mappings$system_prompt$id
  } else {
    unname(system_prompt)
  }
  result_df <- to_factor(result_df, "system_prompt", sp_levels)
  for (fac in names(factors)) {
    levels <- factors[[fac]]
    mapping <- factor_mappings[[fac]]
    slimmed <- !is.null(mapping) && any(mapping$id != mapping$level)
    if (!slimmed && is.numeric(levels)) next
    result_df <- to_factor(result_df, fac, if (slimmed) mapping$id else unname(levels))
  }
  result_df
}

#' @importFrom stats complete.cases
NULL

utils::globalVariables(
  c(".data", "across", "all_of", "cur_data", "desc",
    "n", "n_na", "n_out_of_range", "na_rate", "sd",
    "out_of_range",
    "cor", "correlation", "correlation_mean", "single_lower", "single_upper",
    "ci_lower", "ci_upper", "avg_ci_lower", "avg_ci_upper",
    "boot_ci_lower", "boot_ci_upper", "n_items",
    "mae", "rmse", "n_iter", "item_id", "item_text",
    "dimension", "levels", "boot_mean", "criterion", "n_items")
)
