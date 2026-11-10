#' llmsim: simulation studies with large language models
#'
#' @description
#' `llmsim` runs simulation studies with large language models (LLMs): you
#' describe a study once, the package sends every combination of prompt,
#' item, factor level, model and system prompt to the models, collects the
#' answers in a table, and helps you compare them with a criterion, i.e.
#' reference values such as human ratings or known true values.
#'
#' To get started, read `vignette("getting-started", package = "llmsim")`.
#' Checkpoints, mixed providers, seeds, energy tracking and the other run
#' options are covered in `vignette("advanced-features", package = "llmsim")`.
#'
#' @section A typical study:
#' 1. **Describe the study** with [create_design()]: the prompt template,
#'    the items, the models, the system prompts and the factors. Check the
#'    prompts with [show_prompts()] or [expand_design()].
#' 2. **Run it** with [llm_simulation()]. For long runs, set a folder with
#'    `checkpoint = checkpoint_options(dir = ...)`, so that progress is
#'    saved.
#' 3. **Look at the result** with `print()`, `summary()` and
#'    [cost_summary()]; check failed calls in the `failure_reason` column.
#'    Numeric answers outside a declared range are rejected by
#'    `value_range` (during the run) or [apply_value_range()] (afterwards).
#' 4. **Compare with a criterion:** add the criterion with
#'    [join_criterion()], then use [evaluate_correlations()],
#'    [evaluate_errors()] and [boot_correlations()] (how many iterations are
#'    needed). [aggregate_simulation()] gives mean ratings per group.
#' 5. **Plot** with [plot_distribution()], [plot_correlations()] and
#'    [plot_boot_correlations()].
#' 6. **Share** the result with [archive_simulation()]; [remove_items()] removes the
#'    item texts first if they may not be shared.
#'
#' To try steps 3 to 5 without running a model, use the example data
#' [example_sim] (a finished run) and [example_criterion] (criterion values
#' for its items).
#'
#' @section Which function after a run?:
#' Several functions start from an existing run. They differ in which seeds
#' they use and whether the new calls end up in the same result:
#'
#' | Situation | Use | Seeds | Result |
#' |---|---|---|---|
#' | The run stopped (error, Ctrl-C, crash) | [continue_simulation()] with the checkpoint folder, or the same [llm_simulation()] call again | the original ones | the same run, completed |
#' | Check whether a finished run can be reproduced | [replicate_simulation()] with `seeds = "same"` | the original ones | a separate new result |
#' | Check whether the conclusions hold with new random draws | [replicate_simulation()] | new | a separate new result |
#' | Add iterations, items, models or conditions to a finished run | [extend_simulation()] | new | original and new calls in one result |
#' | Put results you already have into one object | [combine_simulations()] | (no new calls) | one result |
#'
#' In a combined result, the column `simulation_id` tells which run each
#' row comes from.
#'
#' @section Extra arguments (`...`):
#' [llm_simulation()], [continue_simulation()], [replicate_simulation()]
#' and [extend_simulation()] pass extra arguments to the 'ellmer' function
#' that connects to the model, e.g. `api_key` or `api_args`.
#' * **Credentials** (API keys, tokens, authentication headers) are never
#'   stored. When you continue, replicate or extend a run that needs them,
#'   pass them again, or set them as environment variables such as
#'   `OPENAI_API_KEY`.
#' * **Other options** (e.g. `api_args`) are stored with the result.
#'   [continue_simulation()] reuses them and refuses different values,
#'   because they would change the remaining calls; [replicate_simulation()]
#'   and [extend_simulation()] reuse them unless you pass a new value.
#' * **Settings of [llm_simulation()]** such as `retry` cannot be
#'   changed through `...` of [continue_simulation()]; they are taken from
#'   the checkpoint, and such arguments are dropped with a warning.
#'
#' @keywords internal
"_PACKAGE"
