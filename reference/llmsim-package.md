# llmsim: simulation studies with large language models

`llmsim` runs simulation studies with large language models (LLMs): you
describe a study once, the package sends every combination of prompt,
item, factor level, model and system prompt to the models, collects the
answers in a table, and helps you compare them with a criterion, i.e.
reference values such as human ratings or known true values.

To get started, read
[`vignette("getting-started", package = "llmsim")`](https://tima97.github.io/llmsim/articles/getting-started.md).
Checkpoints, mixed providers, seeds, energy tracking and the other run
options are covered in
[`vignette("advanced-features", package = "llmsim")`](https://tima97.github.io/llmsim/articles/advanced-features.md).

## A typical study

1.  **Describe the study** with
    [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md):
    the prompt template, the items, the models, the system prompts and
    the factors. Check the prompts with
    [`show_prompts()`](https://tima97.github.io/llmsim/reference/show_prompts.md)
    or
    [`expand_design()`](https://tima97.github.io/llmsim/reference/expand_design.md).

2.  **Run it** with
    [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).
    For long runs, set a folder with
    `checkpoint = checkpoint_options(dir = ...)`, so that progress is
    saved.

3.  **Look at the result** with
    [`print()`](https://rdrr.io/r/base/print.html),
    [`summary()`](https://rdrr.io/r/base/summary.html) and
    [`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md);
    check failed calls in the `failure_reason` column. Numeric answers
    outside a declared range are rejected by `value_range` (during the
    run) or
    [`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md)
    (afterwards).

4.  **Compare with a criterion:** add the criterion with
    [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md),
    then use
    [`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md),
    [`evaluate_errors()`](https://tima97.github.io/llmsim/reference/evaluate_errors.md)
    and
    [`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
    (how many iterations are needed).
    [`aggregate_simulation()`](https://tima97.github.io/llmsim/reference/aggregate_simulation.md)
    gives mean ratings per group.

5.  **Plot** with
    [`plot_distribution()`](https://tima97.github.io/llmsim/reference/plot_distribution.md),
    [`plot_correlations()`](https://tima97.github.io/llmsim/reference/plot_correlations.md)
    and
    [`plot_boot_correlations()`](https://tima97.github.io/llmsim/reference/plot_boot_correlations.md).

6.  **Share** the result with
    [`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md);
    [`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md)
    removes the item texts first if they may not be shared.

To try steps 3 to 5 without running a model, use the example data
[example_sim](https://tima97.github.io/llmsim/reference/example_sim.md)
(a finished run) and
[example_criterion](https://tima97.github.io/llmsim/reference/example_criterion.md)
(criterion values for its items).

## Which function after a run?

Several functions start from an existing run. They differ in which seeds
they use and whether the new calls end up in the same result:

|  |  |  |  |
|----|----|----|----|
| Situation | Use | Seeds | Result |
| The run stopped (error, Ctrl-C, crash) | [`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md) with the checkpoint folder, or the same [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md) call again | the original ones | the same run, completed |
| Check whether a finished run can be reproduced | [`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md) with `seeds = "same"` | the original ones | a separate new result |
| Check whether the conclusions hold with new random draws | [`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md) | new | a separate new result |
| Add iterations, items, models or conditions to a finished run | [`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md) | new | original and new calls in one result |
| Put results you already have into one object | [`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md) | (no new calls) | one result |

In a combined result, the column `simulation_id` tells which run each
row comes from.

## Extra arguments (`...`)

[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md),
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md),
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md)
and
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
pass extra arguments to the 'ellmer' function that connects to the
model, e.g. `api_key` or `api_args`.

- **Credentials** (API keys, tokens, authentication headers) are never
  stored. When you continue, replicate or extend a run that needs them,
  pass them again, or set them as environment variables such as
  `OPENAI_API_KEY`.

- **Other options** (e.g. `api_args`) are stored with the result.
  [`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
  reuses them and refuses different values, because they would change
  the remaining calls;
  [`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md)
  and
  [`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
  reuse them unless you pass a new value.

- **Settings of
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)**
  such as `retry` cannot be changed through `...` of
  [`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md);
  they are taken from the checkpoint, and such arguments are dropped
  with a warning.

## See also

Useful links:

- <https://github.com/TImA97/llmsim>

- <https://tima97.github.io/llmsim/>

- Report bugs at <https://github.com/TImA97/llmsim/issues>

## Author

**Maintainer**: Tim Angelike <tim.angelike@uni-marburg.de> \[copyright
holder\]

Authors:

- Tim Angelike <tim.angelike@uni-marburg.de> \[copyright holder\]
