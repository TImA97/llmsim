# Run a study again from its result

Runs a simulation again with the same setup as an earlier result: the
same prompt, items, models, system prompts, factors, provider, server
address, model settings and response schema. You do not need the
original code, only the result, e.g. one loaded with
[`read_simulation_archive()`](https://tima97.github.io/llmsim/reference/read_simulation_archive.md)
or [`readRDS()`](https://rdrr.io/r/base/readRDS.html).

## Usage

``` r
replicate_simulation(
  sim_result,
  iterations = NULL,
  seeds = "new",
  items = NULL,
  verbose = TRUE,
  ...
)
```

## Arguments

- sim_result:

  The earlier result: a `sim_result` object from a single
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  run.

- iterations:

  Optional whole number \>= 1: how often each condition is repeated in
  the re-run. `NULL` (default) uses the original number. Must stay at
  the original number when `seeds = "same"`.

- seeds:

  Which seeds to use: `"new"` (default) for new random seeds, `"same"`
  for the seeds of the original run, or a vector of whole numbers with
  one seed per call (see `seeds` in
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).
  New seeds are drawn with R's random number generator, so call
  [`set.seed()`](https://rdrr.io/r/base/Random.html) first if the re-run
  itself should be repeatable.

- items:

  Optional character vector of items (the texts to rate). `NULL`
  (default) uses the items stored in the result. Required if the items
  were removed from the result (with
  [`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md)
  or `strip_items = TRUE`); pass them in the original order, so that
  `item_id` means the same item as before.

- verbose:

  `TRUE` or `FALSE`. If `TRUE` (default), a progress bar and messages
  are shown.

- ...:

  Further arguments passed to
  [`ellmer::chat()`](https://ellmer.tidyverse.org/reference/chat-any.html),
  e.g. an API key (see Details). They replace stored options of the same
  name.

## Value

A `sim_result` object with the result of the re-run.

## Details

Use this to check a study. There are two kinds of check:

**Same seeds (`seeds = "same"`).** A seed is a number that fixes the
random choices a model makes when it writes an answer. With the original
seeds, the re-run repeats the original run as closely as possible. Use
this to test whether the results can be reproduced. Answers can still
differ, because results can change with other hardware, software
versions or model updates. Some providers (e.g. OpenAI, Anthropic)
ignore seeds altogether: their calls are sent without a seed (the `seed`
column is `NA` and a warning is given), so for these models
`seeds = "same"` is not a reproduction test.

**New seeds (`seeds = "new"`, the default).** The re-run makes new
random choices. Use this to test whether your conclusions hold up with
new answers, optionally with more `iterations`.

The re-run is a new, separate run and returns its own result. Like any
run, it saves checkpoints when you pass `checkpoint` (see
[`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md));
an interrupted re-run continues when you call `replicate_simulation()`
again with the same folder. Only a single run can be re-run; for a
combined result (from
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
or
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md))
you get an error. A warning is given if the result was made with another
version of llmsim or ellmer, and, after the re-run, if a model ran on
another server version or with other model files than in the original
run (for providers that report these, such as Ollama; see
`metadata$endpoints`). Such differences can change the results even when
the model and all settings are the same.

Settings that are not arguments here (retries, waiting times, call
order, energy tracking, shortening of long factor levels) are taken from
the original run. If the original result had its items removed, the
re-run's result has them removed too. The value range in force for the
original result is used: the one set during the run together with any
applied afterwards with
[`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md)
(as in
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)),
so the new answers are checked like the existing ones.

**API keys and other credentials.** Credentials (API keys, tokens,
passwords, authentication headers) are never stored in a result. Pass
them again through `...`, or set them as environment variables (e.g.
`OPENAI_API_KEY`). Other options passed through `...` in the original
run (e.g. `api_args`) are stored and reused.

## See also

[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
to finish an interrupted run from its checkpoint
(`replicate_simulation()` always starts a complete new run);
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
to run more and combine it with the original.

## Examples

``` r
if (FALSE) { # \dontrun{
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5.",
  items = c("Item A", "Item B", "Item C"),
  models = "llama3.1:8b",
  system_prompt = "You are a helpful rater."
)
result <- llm_simulation(design, iterations = 5, provider = "ollama",
    response_schema = ellmer::type_object(rating = ellmer::type_integer()))

# Same seeds: does the run reproduce?
same <- replicate_simulation(result, seeds = "same")
all.equal(result$data$rating, same$data$rating)

# New seeds and more iterations: do the conclusions hold?
fresh <- replicate_simulation(result, iterations = 10)
} # }
```
