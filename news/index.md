# Changelog

## llmsim 0.1.0

- Initial CRAN submission.

### Designing a study

- [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md)
  crosses a prompt template with `{{placeholder}}` markers, stimulus
  items, models, system prompts and experimental factors. It warns about
  factors the prompt does not use, duplicated entries and repeated
  spaces in the filled prompts.
- Prompts are sent exactly as written, including line breaks and
  indentation; `{{{{x}}}}` gives a literal `{{x}}` in the prompt.
- [`show_prompts()`](https://tima97.github.io/llmsim/reference/show_prompts.md),
  [`expand_design()`](https://tima97.github.io/llmsim/reference/expand_design.md)
  and
  [`write_design_csv()`](https://tima97.github.io/llmsim/reference/write_design_csv.md)
  show the filled prompts and the full design before anything is run.

### Running a study

- [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  sends every combination of the design to a local or commercial model
  through ‘ellmer’ (e.g. ‘Ollama’, ‘LM Studio’, ‘OpenAI’, ‘Anthropic’)
  and returns a `sim_result` with one row per call.
  - Structured answers via `response_schema`; every field becomes a
    column of its declared type, and `value_range` rejects numeric
    answers outside a valid range.
  - Per-call seeds, a fixed or randomized call order (`call_order`),
    retries with exponential backoff
    ([`retry_options()`](https://tima97.github.io/llmsim/reference/retry_options.md))
    and model settings per model (`ellmer_params`).
  - Checkpoints
    ([`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md))
    save the progress, so an interrupted run continues with
    [`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md).
  - Wrong model names or an unreachable server stop the run early:
    before the first call for local servers, at a model’s first call for
    cloud providers. An account without credit stops the run at any
    call; after adding credit, the run continues with
    [`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md).
  - Optional energy tracking with the ‘Python’ package ‘codecarbon’
    (`track_energy`).
- [`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
  adds a run with changed settings,
  [`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md)
  repeats a run with the same or new seeds, and
  [`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
  joins results.
- [`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md)
  and
  [`read_simulation_archive()`](https://tima97.github.io/llmsim/reference/read_simulation_archive.md)
  store a result with everything needed to repeat it: arguments, seeds,
  prompt, schema, server and model versions, and session information.

### Analyzing a study

- The analysis functions and the correlation plots group by the model
  and every setting that was varied (design factors and system prompts
  with more than one value), unless `group_by` says otherwise.
- [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md)
  give an overview of a result: failed calls, answers per model and
  factor level, tokens, costs and energy.
- [`aggregate_simulation()`](https://tima97.github.io/llmsim/reference/aggregate_simulation.md)
  summarizes the answers per group (mean or any other function) with
  standard errors and confidence intervals, optionally from the
  bootstrap.
- [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
  adds criterion values, such as human ratings;
  [`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)
  and
  [`evaluate_errors()`](https://tima97.github.io/llmsim/reference/evaluate_errors.md)
  compare the model’s answers with them.
- [`boot_means()`](https://tima97.github.io/llmsim/reference/boot_means.md)
  and
  [`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
  show how the results stabilize with the number of iterations, to plan
  how many repetitions a study needs.
- [`missingness_report()`](https://tima97.github.io/llmsim/reference/missingness_report.md)
  lists missing answers per group;
  [`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md)
  applies a valid range afterwards.
- [`plot_distribution()`](https://tima97.github.io/llmsim/reference/plot_distribution.md),
  [`plot_correlations()`](https://tima97.github.io/llmsim/reference/plot_correlations.md)
  and
  [`plot_boot_correlations()`](https://tima97.github.io/llmsim/reference/plot_boot_correlations.md)
  draw the results with
  [`theme_simulation()`](https://tima97.github.io/llmsim/reference/theme_simulation.md).
