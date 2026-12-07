# llmsim 0.1.1

* Initial CRAN submission.

## Designing a study

* `create_design()` crosses a prompt template with `{{placeholder}}` markers,
  stimulus items, models, system prompts and experimental factors. It warns
  about factors the prompt does not use, duplicated entries and repeated
  spaces in the filled prompts.
* Prompts are sent exactly as written, including line breaks and
  indentation; `{{{{x}}}}` gives a literal `{{x}}` in the prompt.
* `show_prompts()`, `expand_design()` and `write_design_csv()` show the
  filled prompts and the full design before anything is run.

## Running a study

* `llm_simulation()` sends every combination of the design to a local or
  commercial model through 'ellmer' (e.g. 'Ollama', 'LM Studio', 'OpenAI',
  'Anthropic') and returns a `sim_result` with one row per call.
  * Structured answers via `response_schema`; every field becomes a column of
    its declared type, and `value_range` rejects numeric answers outside a
    valid range.
  * Per-call seeds, a fixed or randomized call order (`call_order`), retries
    with exponential backoff (`retry_options()`) and model settings per model
    (`ellmer_params`).
  * Checkpoints (`checkpoint_options()`) save the progress, so an interrupted
    run continues with `continue_simulation()`.
  * Wrong model names or an unreachable server stop the run early: before
    the first call for local servers, at a model's first call for cloud
    providers. An account without credit stops the run at any call; after
    adding credit, the run continues with `continue_simulation()`.
  * Optional energy tracking with the 'Python' package 'codecarbon'
    (`track_energy`).
* `extend_simulation()` adds a run with changed settings,
  `replicate_simulation()` repeats a run with the same or new seeds, and
  `combine_simulations()` joins results.
* `archive_simulation()` and `read_simulation_archive()` store a result with
  everything needed to repeat it: arguments, seeds, prompt, schema, server and
  model versions, and session information.

## Analyzing a study

* The analysis functions and the correlation plots group by the model and
  every setting that was varied (design factors and system prompts with more
  than one value), unless `group_by` says otherwise.
* `print()`, `summary()` and `cost_summary()` give an overview of a result:
  failed calls, answers per model and factor level, tokens, costs and energy.
* `aggregate_simulation()` summarizes the answers per group (mean or any other
  function) with standard errors and confidence intervals, optionally from the
  bootstrap.
* `join_criterion()` adds criterion values, such as human ratings;
  `evaluate_correlations()` and `evaluate_errors()` compare the model's
  answers with them.
* `boot_means()` and `boot_correlations()` show how the results stabilize
  with the number of iterations, to plan how many repetitions a study needs.
* `missingness_report()` lists missing answers per group;
  `apply_value_range()` applies a valid range afterwards.
* `plot_distribution()`, `plot_correlations()` and `plot_boot_correlations()`
  draw the results with `theme_simulation()`.
