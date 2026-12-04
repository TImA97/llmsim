#' Apply inter-call delay
#'
#' Internal wrapper around [Sys.sleep()] that allows mocking in tests.
#'
#' @param seconds Numeric >= 0. Seconds to sleep.
#'
#' @noRd
._apply_delay <- function(seconds) {
  if (seconds > 0) Sys.sleep(seconds)
}

# ------------------------------------------------------------------
# Inner simulation loop -- wrapped for error-time checkpoint save
# ------------------------------------------------------------------

#' Draw the progress line
#'
#' Redraws the whole line (bar, percentage and remaining time) from its
#' start, so the remaining-time text replaces the previous one instead of
#' being appended to it.
#'
#' @param done Number of completed calls.
#' @param total Number of calls in the progress group.
#' @param remaining Estimated seconds left, or `NA`.
#' @param width Width of the bar in characters.
#'
#' @noRd
._draw_progress <- function(done, total, remaining = NA_real_, width = 50) {
  share <- if (total > 0) min(done / total, 1) else 1
  filled <- round(width * share)
  eta <- if (is.na(remaining) || done >= total) "" else
    paste0("~", ._format_duration(remaining), " left")
  # The fixed-width ETA field overwrites a longer previous text
  cat(sprintf("\r  |%s%s| %3d%% %-14s", strrep("=", filled), strrep(" ", width - filled),
              round(100 * share), eta))
  utils::flush.console()
  invisible(NULL)
}

#' Format a number of seconds as a short duration
#'
#' @param seconds Numeric scalar.
#'
#' Below a minute the time is rounded to 5 seconds, so that the remaining
#' time does not jump by a second or two after each call; a time that
#' rounds to 60 seconds is shown as `"1m"`.
#'
#' @return Character scalar such as `"<10s"`, `"45s"`, `"12m"` or `"3.5h"`.
#'
#' @noRd
._format_duration <- function(seconds) {
  if (seconds < 10) {
    "<10s"
  } else if (seconds < 57.5) {
    sprintf("%.0fs", 5 * round(seconds / 5))
  } else if (seconds < 5400) {
    sprintf("%.0fm", max(1, seconds / 60))
  } else {
    sprintf("%.1fh", seconds / 3600)
  }
}

#' Check that a checkpoint holds the first calls of the run order
#'
#' A resumed run continues after the calls saved in the checkpoint, so these
#' must be exactly the first calls of the (recomputed) run order. Otherwise
#' some calls would run twice and others never.
#'
#' @param saved_results Rows saved in the checkpoint.
#' @param tasks Condition grid with one row per call, in grid order.
#' @param run_order Permutation of `tasks` in which the calls run.
#' @param checkpoint_dir Checkpoint folder, for the message.
#'
#' @return `invisible(NULL)`; an error if the saved calls do not match.
#'
#' @noRd
._check_saved_calls <- function(saved_results, tasks, run_order, checkpoint_dir) {
  n <- nrow(saved_results)
  if (n == 0 || !all(c("condition_id", "iteration") %in% names(saved_results))) {
    return(invisible(NULL))
  }
  expected <- tasks[run_order[seq_len(n)], c("condition_id", "iteration")]
  saved <- saved_results[, c("condition_id", "iteration")]
  same <- as.integer(saved$condition_id) == as.integer(expected$condition_id) &
    as.integer(saved$iteration) == as.integer(expected$iteration)
  if (!isTRUE(all(same))) {
    stop("The calls saved in the checkpoint in '", checkpoint_dir, "' are not the ",
         "first ", n, " calls of this run's call order (first difference at call ",
         which(!same)[1], "). Continuing would repeat some calls and skip others. ",
         "Start a fresh run in a new checkpoint folder.", call. = FALSE)
  }
  invisible(NULL)
}

#' Determine the order in which the calls of a simulation are run
#'
#' `"grid"` runs the calls in condition-grid order (models one after
#' another; within a model, all iterations of a condition back to back).
#' `"random_within_model"` keeps models one after another but shuffles the
#' calls within each model. `"random"` shuffles all calls. Shuffling spreads
#' slow changes over time (server load, rate limiting, model updates) evenly
#' across conditions instead of confounding them with condition order.
#'
#' The shuffle uses a random number stream derived from the seeds, so the
#' same seeds always give the same order, and the user's random number
#' state is left unchanged.
#'
#' @param tasks Condition grid with one row per call.
#' @param seeds Seeds in grid order.
#' @param call_order One of `"grid"`, `"random_within_model"`, `"random"`.
#'
#' @return Integer vector: grid positions in run order.
#'
#' @noRd
._call_order <- function(tasks, seeds, call_order = "grid") {
  n <- nrow(tasks)
  if (call_order == "grid" || n < 2) return(seq_len(n))

  ._with_local_seed(sum(as.numeric(seeds)) %% .Machine$integer.max, {
    if (call_order == "random") {
      sample.int(n)
    } else {
      # Model blocks keep the grid's model order; calls within each block
      # are shuffled.
      model_seq <- unique(tasks$model)
      unlist(lapply(model_seq, function(m) {
        idx <- which(tasks$model == m)
        idx[sample.int(length(idx))]
      }), use.names = FALSE)
    }
  })
}

#' Evaluate an expression with a temporary random seed
#'
#' Sets the seed, evaluates `expr`, and restores the previous random number
#' state afterwards.
#'
#' @param seed Integer seed.
#' @param expr Expression to evaluate.
#'
#' @return The value of `expr`.
#'
#' @noRd
._with_local_seed <- function(seed, expr) {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = globalenv())
  old_kind <- RNGkind()
  on.exit({
    suppressWarnings(RNGkind(old_kind[1], old_kind[2], old_kind[3]))
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  })
  # R's default generator, whatever the session uses, so that the same seed
  # gives the same draws in every session (e.g. the call order of a resumed
  # run after RNGkind("L'Ecuyer-CMRG") was set for parallel work)
  suppressWarnings(set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
                            sample.kind = "Rejection"))
  expr
}

#' Run all LLM calls of a simulation
#'
#' Runs the calls in the order of the rows of `tasks`, skipping those
#' already completed in a checkpoint (`first_task`), and returns one result
#' row per call in that order. Checkpoints are written every
#' `checkpoint_interval` calls, on error or interrupt, and at the end.
#'
#' @param tasks Condition grid in run order.
#' @param seed_order Integer vector: for each row of `tasks`, its position
#'   in `all_seeds` (the grid position of the call).
#' @param per_model_progress Logical: show one progress bar per model (calls
#'   of a model run consecutively) instead of one bar for all calls.
#' @param all_seeds Seeds in grid order; stored unchanged in checkpoints.
#' @param first_task Position in `tasks` of the first call still to run
#'   (`total_calls + 1` when nothing is left). Checkpoints keep this
#'   position under the historical field name `seed_idx`.
#' @param result_count Number of calls already completed.
#' @param resume_results Data frame of completed calls from a checkpoint.
#' @param versions Named list of llmsim/ellmer versions to record in
#'   checkpoints (see `._save_checkpoint()`).
#' @inheritParams llm_simulation
#'
#' @return A data frame with one row per call, in run order.
#'
#' @noRd
._run_simulation_loop <- function(tasks, items, prompt, provider, host_url,
                                  response_schema, all_seeds, first_task,
                                  value_range = NULL,
                                  result_count,
                                  resume_results = NULL,
                                  checkpoint_dir, checkpoint_interval,
                                  call_args_hash,
                                  call_args,
                                  versions = NULL,
                                  max_retries, backoff_base, backoff_max,
                                  ellmer_params,
                                  delay,
                                  verbose,
                                  show_errors,
                                  tracker = NULL,
                                  seed_order = seq_len(nrow(tasks)),
                                  per_model_progress = TRUE,
                                  resume_energy_blocks = NULL,
                                  ...) {

  total_calls <- nrow(tasks)

  # Pre-allocated result list -- bind_rows only at checkpoint time & end
  all_results <- vector("list", total_calls)

  # When resuming, pre-fill completed results from the checkpoint so that
  # periodic saves and the final bind_rows include previously finished calls.
  if (!is.null(resume_results) && result_count > 0L) {
    all_results[seq_len(result_count)] <- split(
      resume_results, seq_len(result_count)
    )
  }

  # Completed results bound into one data frame so far. Periodic checkpoints
  # only bind the rows added since the previous save.
  bound_df <- NULL
  bound_n <- 0L
  # Calls completed since the last periodic checkpoint save
  checkpoint_counter <- 0
  completed_results <- function() {
    if (result_count > bound_n) {
      bound_df <<- dplyr::bind_rows(bound_df,
                                    all_results[(bound_n + 1):result_count])
      bound_n <<- result_count
    }
    if (is.null(bound_df)) data.frame() else bound_df
  }

  # Energy is measured per block of consecutive calls (one codecarbon task
  # per block). A block ends at each checkpoint save, when the next call
  # belongs to another model (if each model's calls run as one block), and
  # when the run ends or stops. Its energy is then split among its calls by
  # duration (energy_kwh_share), and the measured block is recorded in
  # energy_blocks. Blocks always end before rows are saved or bound, so
  # saved rows carry their final share.
  energy_blocks <- resume_energy_blocks
  # Models whose first call in this session has been made
  models_called <- character()
  block_task <- NULL
  block_first <- NA_integer_
  block_start_time <- NULL
  block_id <- if (is.null(energy_blocks)) 0L else max(c(0L, energy_blocks$block))

  close_block <- function() {
    if (is.null(block_task)) return(invisible(NULL))
    kwh <- ._stop_energy_block(tracker, block_task)
    block_task <<- NULL
    if (result_count < block_first) return(invisible(NULL))
    idx <- block_first:result_count
    durations <- vapply(all_results[idx],
                        function(r) suppressWarnings(as.numeric(r$duration_ms)),
                        numeric(1))
    shares <- ._split_block_energy(kwh, durations)
    for (k in seq_along(idx)) {
      all_results[[idx[k]]]$energy_kwh_share <<- shares[k]
    }
    models <- unique(vapply(all_results[idx], function(r) as.character(r$model),
                            character(1)))
    energy_blocks <<- rbind(energy_blocks, data.frame(
      block      = block_id,
      model      = if (length(models) == 1) models else "mixed",
      first_call = block_first,
      last_call  = result_count,
      n_calls    = length(idx),
      seconds    = as.numeric(difftime(Sys.time(), block_start_time, units = "secs")),
      energy_kwh = kwh,
      stringsAsFactors = FALSE
    ))
    invisible(NULL)
  }

  # Progress is shown per model when each model's calls run as one block,
  # otherwise as a single bar over all calls.
  progress_group <- if (per_model_progress) tasks$model else rep("all calls", total_calls)
  group_names <- unique(progress_group)
  group_sizes <- table(progress_group)[group_names]
  current_group <- NULL
  group_done <- 0
  group_done_at_start <- 0
  group_start_time <- Sys.time()
  # bar_size: size of the progress group while its bar is shown, NULL when
  # no bar is active
  bar_size <- NULL

  close_progress <- function() {
    if (!is.null(bar_size)) {
      cat("\n")
      bar_size <<- NULL
    }
  }

  # On an error or a user interrupt (Ctrl-C / Esc), save every completed
  # call before the condition propagates. The checkpoint position is derived
  # from the number of stored results (not the loop index), so a call whose
  # result was already stored is not run a second time on resume.
  save_on_abort <- function(cond) {
    close_progress()
    tryCatch(close_block(), error = function(e) NULL)
    if (is.null(checkpoint_dir)) return(invisible(NULL))
    saved <- tryCatch({
      ._save_checkpoint(completed_results(), all_seeds, result_count + 1,
                        call_args_hash, checkpoint_dir, call_args,
                        energy_blocks = energy_blocks, versions = versions)
      TRUE
    }, error = function(e) {
      warning("Could not save checkpoint: ", conditionMessage(e), call. = FALSE)
      FALSE
    })
    if (saved) {
      message("\n", result_count, " of ", total_calls,
              " calls saved to checkpoint '", checkpoint_dir, "'. ",
              "To resume, run the same call again with this checkpoint folder: ",
              "llm_simulation(), extend_simulation() or replicate_simulation() ",
              "continue where they stopped. A run of llm_simulation() can also ",
              "be resumed with continue_simulation(\"", checkpoint_dir, "\").")
    }
  }

  withCallingHandlers(
    {
      for (t in seq_len(total_calls)) {
        if (t < first_task) next

        # Start a new progress bar when the progress group changes
        if (verbose && !identical(progress_group[t], current_group)) {
          close_progress()
          current_group <- progress_group[t]
          g_idx <- match(current_group, group_names)
          # Calls of this group already completed (when resuming)
          group_done <- sum(progress_group[seq_len(t - 1)] == current_group)
          group_done_at_start <- group_done
          group_start_time <- Sys.time()
          if (per_model_progress) {
            cat(sprintf("\nModel %d/%d: %s\n", g_idx, length(group_names),
                        current_group))
          } else {
            # call_order = "random": one bar for all calls of all models
            n_models <- length(unique(tasks$model))
            cat(sprintf("\nAll %d calls (%d model%s, random order)\n", total_calls,
                        n_models, if (n_models == 1) "" else "s"))
          }
          bar_size <- group_sizes[[g_idx]]
          ._draw_progress(group_done, bar_size)
        }

        if (!is.null(tracker) && is.null(block_task)) {
          block_id <- block_id + 1L
          block_task <- ._start_energy_block(tracker, block_id)
          block_first <- result_count + 1L
          block_start_time <- Sys.time()
        }

        task <- tasks[t, ]
        item <- items[task$item_id]

        filled_prompt <- ._fill_placeholders(prompt, task, item)

        row_df <- ._run_single_call(
          condition = task,
          filled_prompt = filled_prompt,
          response_schema = response_schema,
          value_range = value_range,
          seed = all_seeds[seed_order[t]],
          provider = provider,
          host_url = host_url,
          max_retries = max_retries,
          backoff_base = backoff_base,
          backoff_max = backoff_max,
          ellmer_params = ellmer_params,
          show_errors = show_errors,
          retry_setup = t > first_task,
          ...
        )

        # A first call of a model that is rejected with 401 (wrong or
        # missing key), 403 (no access) or 404 (unknown model or address)
        # means that every other call of the model would fail the same way,
        # so the run stops here. Later failures of the model are kept as
        # rows and the run continues.
        status <- attr(row_df, "http_status")
        out_of_credit <- isTRUE(attr(row_df, "out_of_credit"))
        missing_key <- attr(row_df, "missing_key")
        attr(row_df, "http_status") <- NULL
        attr(row_df, "out_of_credit") <- NULL
        attr(row_df, "missing_key") <- NULL
        model_name <- as.character(task$model)
        # Without an API key no call of the model can succeed; 'ellmer'
        # reports this before any request, so there is no HTTP status
        if (!is.null(missing_key) && !is.na(missing_key)) {
          stop("Model \"", model_name, "\" cannot be used: no API key was found ",
               "(the environment variable ", missing_key, " is not set), so the ",
               "run was stopped. Set the variable (e.g. in .Renviron) or pass ",
               "credentials, then continue the run.", call. = FALSE)
        }
        # An account without credit fails every further call as well, at
        # any point of the run, so the run stops here too.
        if (out_of_credit) {
          stop("The account used for model \"", model_name, "\" has no credit ",
               "left (HTTP ", status, "), so the run was stopped:\n",
               row_df$failure_reason[1], call. = FALSE)
        }
        if (!model_name %in% models_called) {
          models_called <- c(models_called, model_name)
          if (isTRUE(status %in% c(401, 403, 404))) {
            stop("Model \"", model_name, "\" cannot be used (HTTP ", status,
                 "), so the run was stopped at its first call:\n",
                 row_df$failure_reason[1], call. = FALSE)
          }
        }

        # The row is stored before the count is increased, so an interrupt
        # between the two lines never leaves a count without its row
        all_results[[result_count + 1]] <- row_df
        result_count <- result_count + 1

        # Inter-call delay (0 by default, i.e. no-op)
        ._apply_delay(delay)

        if (verbose) {
          group_done <- group_done + 1
          # Remaining time, estimated from the calls run in this session
          run_now <- group_done - group_done_at_start
          remaining <- if (run_now > 1) {
            elapsed <- as.numeric(difftime(Sys.time(), group_start_time, units = "secs"))
            elapsed / run_now * (bar_size - group_done)
          } else {
            NA_real_
          }
          ._draw_progress(group_done, bar_size, remaining)
        }

        # Periodic checkpoint save; the energy block ends before it
        checkpoint_counter <- checkpoint_counter + 1
        save_now <- checkpoint_counter >= checkpoint_interval
        model_changes <- per_model_progress && t < total_calls &&
          tasks$model[t + 1] != tasks$model[t]
        if (save_now || model_changes || t == total_calls) close_block()
        if (save_now) {
          ._save_checkpoint(completed_results(), all_seeds,
                           result_count + 1, call_args_hash, checkpoint_dir, call_args,
                           energy_blocks = energy_blocks, versions = versions)
          checkpoint_counter <- 0
        }
      }

      close_progress()
    },
    error = save_on_abort,
    interrupt = save_on_abort
  )

  close_block()
  result_df <- completed_results()

  # The final checkpoint always holds the complete result. It is removed by
  # llm_simulation() once the sim_result has been built successfully (when
  # checkpoint_options(cleanup = TRUE)).
  if (!is.null(checkpoint_dir)) {
    ._save_checkpoint(result_df, all_seeds,
                      total_calls + 1, call_args_hash, checkpoint_dir, call_args,
                      energy_blocks = energy_blocks, versions = versions)
  }

  attr(result_df, "energy_blocks") <- energy_blocks
  result_df
}

#' Make one LLM call and return it as a one-row data frame
#'
#' Creates the chat handle (with retries when `retry_setup` is `TRUE`),
#' sends `filled_prompt` with retries, converts the answer to schema
#' columns, records schema-conversion and value-range problems in
#' `failure_reason` (keeping the model's answer in `failure_response`),
#' and assembles the row.
#'
#' @param condition One row of the condition grid (a one-row data frame
#'   with `model`, `system_prompt`, `item_id`, `iteration`,
#'   `condition_id` and the factor columns); its columns become the
#'   leading columns of the result row.
#' @param filled_prompt The prompt template with all placeholders filled.
#' @param response_schema,value_range,provider,host_url,ellmer_params,
#'   show_errors As in [llm_simulation()].
#' @param seed The seed for this call.
#' @param max_retries,backoff_base,backoff_max Retry settings, as in
#'   [retry_options()].
#' @param retry_setup `TRUE` for every call except the first this session
#'   attempts: chat creation is then retried like the call itself, while a
#'   failure of the very first call stops the run as a configuration error.
#' @param ... Passed to `._create_chat_handle()` (chat arguments).
#'
#' @return A one-row data frame: the condition columns, the call metadata
#'   (`temperature`, timing, tokens, cost, `failure_reason`,
#'   `failure_response`, `number_of_retries`, `seed`,
#'   `energy_kwh_share`) and one column per schema field. For a failed
#'   call, `attr(row, "http_status")` carries the HTTP status and
#'   `attr(row, "out_of_credit")` whether the account has no credit left
#'   (`._is_out_of_credit()`) and `attr(row, "missing_key")` the name of an
#'   API key variable that was not set (`._missing_key_var()`), so the run
#'   loop can tell configuration and
#'   account errors from other failures; the loop removes both, so they
#'   never become columns.
#'
#' @noRd
._run_single_call <- function(condition, filled_prompt,
                              response_schema, value_range = NULL, seed,
                              provider, host_url,
                              max_retries, backoff_base, backoff_max,
                              ellmer_params,
                              show_errors,
                              retry_setup = FALSE,
                              ...) {

  call_start <- Sys.time()

  resolved_params <- ._model_params(ellmer_params, condition$model)

  create_chat <- function() {
    ._create_chat_handle(
      provider = provider,
      model    = condition$model,
      host_url = host_url,
      system_prompt = condition$system_prompt,
      seed = seed,
      ellmer_params = resolved_params,
      ...
    )
  }
  # Creating a chat can contact the server (e.g. Ollama checks that the
  # model is installed). Once this session has attempted any call, a
  # failure here is most likely temporary (server restarting), so it is
  # retried; for the first call of the session it points to a
  # configuration error and stops the run right away.
  chat_handle <- if (retry_setup) {
    ._retry_on_error(create_chat, max_retries, backoff_base, backoff_max)
  } else {
    create_chat()
  }

  llm_result <- ._dispatch_with_retry(chat_handle, filled_prompt, response_schema,
                                      max_retries, backoff_base, backoff_max)

  # Values that do not match their declared schema type are stored as NA
  # and reported in failure_reason.
  schema_fields <- ._extract_schema_fields(llm_result$parsed, response_schema)
  problems <- attr(schema_fields, "problems")
  attr(schema_fields, "problems") <- NULL
  # Values outside a declared value_range are rejected the same way: NA +
  # problem text, while the other fields of the call are kept. The check
  # runs here, while the model's answer is still available, so the
  # failure_response rule below keeps it for these rows without extra code.
  if (!is.null(value_range)) {
    vr_check <- ._check_value_range(schema_fields, value_range)
    schema_fields <- vr_check$fields
    problems <- c(problems, vr_check$problems)
  }
  failure_reason <- llm_result$metadata$failure_reason
  if (length(problems) > 0) {
    failure_reason <- paste(c(if (!is.na(failure_reason)) failure_reason, problems),
                            collapse = "; ")
  }
  # The model's raw answer is kept only for failed or invalid calls, where it
  # shows what the model actually returned (capped to keep results small).
  failure_response <- llm_result$metadata$failure_response
  failure_response <- if (is.na(failure_reason) || is.null(failure_response)) {
    NA_character_
  } else {
    substr(as.character(failure_response), 1, 10000)
  }

  if (show_errors && !is.na(failure_reason)) {
    message(sprintf("[ERROR] model=%s, item_id=%d, iteration=%d: %s",
                    condition$model,
                    condition$item_id,
                    condition$iteration,
                    failure_reason))
  }

  temperature_val <- if (is.list(resolved_params) &&
                         "temperature" %in% names(resolved_params)) {
    resolved_params[["temperature"]]
  } else {
    NA_real_
  }

  base_row <- data.frame(
    temperature          = temperature_val,
    iteration_start_time = call_start,
    duration_ms          = llm_result$metadata$duration_ms,
    tokens_in            = llm_result$metadata$tokens_in,
    tokens_out           = llm_result$metadata$tokens_out,
    cost_usd             = llm_result$metadata$cost_usd,
    failure_reason       = as.character(failure_reason),
    failure_response     = failure_response,
    number_of_retries    = llm_result$metadata$number_of_retries,
    seed                 = if (isFALSE(attr(chat_handle, "seed_applied"))) NA_real_ else seed,
    # Filled in by the simulation loop when the call's energy block ends
    energy_kwh_share     = NA_real_,
    stringsAsFactors = FALSE
  )

  row <- cbind(condition, base_row, schema_fields)
  # The HTTP status of a failed call lets the loop tell configuration errors
  # (wrong key, unknown model) from other failures; it is not a column.
  status <- llm_result$metadata$http_status
  attr(row, "http_status") <- if (is.null(status)) NA_real_ else status
  attr(row, "out_of_credit") <- isTRUE(llm_result$metadata$out_of_credit)
  key <- llm_result$metadata$missing_key
  attr(row, "missing_key") <- if (is.null(key)) NA_character_ else key
  row
}


#' Generate seeds for LLM calls
#'
#' Creates a numeric vector of unique seeds, one per LLM call.
#'
#' @param n The total number of seeds required.
#' @param seeds Optional pre-generated seeds. If `NULL`, seeds are drawn
#'   uniformly from the integer range `1` to `1e9` without replacement.
#'
#' @return A numeric vector of length `n`.
#'
#' @noRd
._generate_seeds <- function(n, seeds = NULL) {
  if (is.null(seeds)) {
    # sample.int() samples directly from the range without materializing
    # the full 1:1e9 vector (a ~4 GB allocation).
    sample.int(1e9, size = n, replace = FALSE)
  } else {
    checkmate::assertNumeric(seeds, len = n, any.missing = FALSE)
    seeds
  }
}
