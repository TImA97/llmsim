# Package index

## Design a study

Combine a prompt template, items, models, system prompts and factors
into a design, and look at the prompts before anything is run.

- [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md)
  : Create a study design

- [`show_prompts()`](https://tima97.github.io/llmsim/reference/show_prompts.md)
  : Show the prompts of a study design

- [`expand_design()`](https://tima97.github.io/llmsim/reference/expand_design.md)
  : Show the condition grid with item texts and prompts

- [`write_design_csv()`](https://tima97.github.io/llmsim/reference/write_design_csv.md)
  : Save the conditions of a design as a CSV file

- [`print(`*`<sim_design>`*`)`](https://tima97.github.io/llmsim/reference/print.sim_design.md)
  : Print an overview of a study design

- [`` `$`( ``*`<sim_design>`*`)`](https://tima97.github.io/llmsim/reference/cash-.sim_design.md)
  :

  Get parts of a study design with `$`

## Run a simulation

Send every combination of the design to the models.

- [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  : Run an LLM simulation study
- [`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md)
  : Settings for saving progress during a run
- [`retry_options()`](https://tima97.github.io/llmsim/reference/retry_options.md)
  : Settings for retrying failed calls
- [`print(`*`<checkpoint_options>`*`)`](https://tima97.github.io/llmsim/reference/print_options.md)
  [`print(`*`<retry_options>`*`)`](https://tima97.github.io/llmsim/reference/print_options.md)
  : Print checkpoint or retry settings

## Continue, extend and combine

Resume an interrupted run, add iterations, models or conditions, repeat
a run, or merge several results.

- [`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
  : Resume an interrupted run
- [`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
  : Add a new run to an existing result
- [`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md)
  : Run a study again from its result
- [`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
  : Combine several results into one

## Simulation archives

Store a result with everything needed to reproduce it.

- [`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md)
  : Save a result as a simulation archive
- [`read_simulation_archive()`](https://tima97.github.io/llmsim/reference/read_simulation_archive.md)
  : Load a simulation archive

## Inspect results

Print, summarize and clean a result, and check failures and costs.

- [`print(`*`<sim_result>`*`)`](https://tima97.github.io/llmsim/reference/print.sim_result.md)
  : Print a short overview of a result

- [`summary(`*`<sim_result>`*`)`](https://tima97.github.io/llmsim/reference/summary.sim_result.md)
  : Summarize the responses of a result

- [`` `$`( ``*`<sim_result>`*`)`](https://tima97.github.io/llmsim/reference/cash-.sim_result.md)
  :

  Get a column of a result with `$`

- [`missingness_report()`](https://tima97.github.io/llmsim/reference/missingness_report.md)
  : Report missing answers

- [`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md)
  : Re-check the value range of an existing result

- [`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md)
  : Remove the item texts from a result

- [`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md)
  : Summarize cost, tokens, time and energy of a run

- [`print(`*`<cost_summary>`*`)`](https://tima97.github.io/llmsim/reference/print.cost_summary.md)
  : Print a cost summary

## Analyze results

Aggregate ratings and compare them with a criterion.

- [`aggregate_simulation()`](https://tima97.github.io/llmsim/reference/aggregate_simulation.md)
  : Summarize ratings per item, model or condition
- [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
  : Add criterion values to simulation results
- [`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)
  : Correlate model ratings with criterion values
- [`evaluate_errors()`](https://tima97.github.io/llmsim/reference/evaluate_errors.md)
  : Measure how far model ratings are from criterion values
- [`boot_means()`](https://tima97.github.io/llmsim/reference/boot_means.md)
  : Simulate average ratings for smaller numbers of iterations
- [`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
  : Correlation with the criterion for different numbers of iterations

## Plots

- [`plot_distribution()`](https://tima97.github.io/llmsim/reference/plot_distribution.md)
  : Plot the distribution of ratings
- [`plot_correlations()`](https://tima97.github.io/llmsim/reference/plot_correlations.md)
  : Plot correlations with the criterion
- [`plot_boot_correlations()`](https://tima97.github.io/llmsim/reference/plot_boot_correlations.md)
  : Plot correlation with the criterion by number of iterations
- [`theme_simulation()`](https://tima97.github.io/llmsim/reference/theme_simulation.md)
  : Plot theme of llmsim

## Example data

- [`example_sim`](https://tima97.github.io/llmsim/reference/example_sim.md)
  : Example result of a simulation study
- [`example_criterion`](https://tima97.github.io/llmsim/reference/example_criterion.md)
  : Example criterion values for the example result

## Package overview

- [`llmsim`](https://tima97.github.io/llmsim/reference/llmsim-package.md)
  [`llmsim-package`](https://tima97.github.io/llmsim/reference/llmsim-package.md)
  : llmsim: simulation studies with large language models
