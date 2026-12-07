# Save a result as a simulation archive

Saves a result together with everything needed to understand and repeat
the study in one compressed file (a `.tar.gz` archive). We call this
file a simulation archive. Use it to archive a study, to share it with
co-authors or reviewers, or to attach it to a paper.

## Usage

``` r
archive_simulation(sim_result, path)
```

## Arguments

- sim_result:

  The result to save: a `sim_result` object from
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md),
  [`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
  or
  [`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md).

- path:

  File name of the archive, ending in `.tar.gz`, e.g.
  `"my_study.tar.gz"`.

## Value

`path`, invisibly.

## Details

Load the archive again with
[`read_simulation_archive()`](https://tima97.github.io/llmsim/reference/read_simulation_archive.md),
e.g. on another computer. The loaded result can be analyzed as usual or
run again with
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md).
The archive can also be opened with any archive program; some files in
it are plain text, so people without R can read the setup.

**Contents of the archive.**

- `sim_result.rds`: the complete result (data and metadata).

- `config.json`: all settings of the run as readable text: prompt,
  items, factors, models, system prompts, provider, server address,
  model settings, iterations, retry settings, a description of the
  response schema, and the versions of llmsim and ellmer.

- `seeds.rds`: the seeds of all calls.

- `session_info.txt`: R version, operating system and package versions.

- `prompt_template.txt`: the prompt template.

- `response_schema.rds`: the response schema as an R object.

For a combined result, `config.json` describes every run, and there is
one `prompt_template_<n>.txt` and `response_schema_<n>.rds` per run.

**Private data.** The archive contains the item texts in plain text,
unless they were removed with
[`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md)
or `strip_items = TRUE` in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).
Removing them makes the study harder to repeat, so a warning reminds you
that the items must then be shared separately. API keys and other
credentials are never stored in a result, so they are not in the archive
either.

## Examples

``` r
# Written to a temporary folder here; use a path of your choice
archive_file <- file.path(tempdir(), "my_study.tar.gz")
archive_simulation(example_sim, archive_file)

# Later, or on another machine
loaded <- read_simulation_archive(archive_file)
#> Warning: Result was created with llmsim 0.1.0 and ellmer 0.5.0; installed are llmsim 0.1.1 and ellmer 0.5.2. Results of new calls may differ.
```
