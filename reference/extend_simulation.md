# Add a new run to an existing result

Runs a new simulation that reuses the settings of an existing result,
with the changes you ask for, and returns both runs together as one
result. Use this to add more items, more models, more iterations or a
different temperature to a study without typing the whole setup again.

## Usage

``` r
extend_simulation(
  sim_result,
  prompt = NULL,
  items = NULL,
  models = NULL,
  system_prompt = NULL,
  factors = NULL,
  iterations = NULL,
  response_schema = NULL,
  value_range = NULL,
  ellmer_params = NULL,
  provider = NULL,
  host_url = NULL,
  strip_items = NULL,
  checkpoint = checkpoint_options(),
  verbose = TRUE,
  ...
)
```

## Arguments

- sim_result:

  The existing result: a `sim_result` object from
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md),
  `extend_simulation()` or
  [`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md).
  For a combined result, the settings of its last run are used.

- prompt:

  Optional new prompt template (a character string with `{{item}}` and
  your factor placeholders). `NULL` (default) keeps the existing prompt.

- items:

  Optional character vector of items (the texts to rate) for the new
  run, e.g. `c("new item 1", "new item 2")`. `NULL` (default) keeps the
  existing items. Required if the existing result's items were removed
  with
  [`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md)
  or `strip_items = TRUE`.

- models:

  Optional character vector of model names for the new run, e.g.
  `c("llama3.1:8b", "qwen3:8b")`. `NULL` (default) keeps the existing
  models.

- system_prompt:

  Optional character vector of system prompts for the new run. `NULL`
  (default) keeps the existing ones.

- factors:

  Optional named list of factors for the new run, as in
  [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md),
  e.g. `list(style = c("formal", "casual"))`. `NULL` (default) keeps the
  existing factors.

- iterations:

  Optional whole number \>= 1: how often each condition is repeated in
  the new run. `NULL` (default) keeps the existing number.

- response_schema:

  Optional description of the answer format, made with
  [`ellmer::type_object()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  (see
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).
  `NULL` (default) keeps the existing schema. A different schema gives
  different columns, which are filled with `NA` where a run has no such
  column. A field that keeps its name must keep its kind of value
  (number, `TRUE`/`FALSE` or text), and so must a factor that keeps its
  name; otherwise the function stops before any call is made.

- value_range:

  Optional valid ranges for numeric answers, as a named list (see
  `value_range` in
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).
  `NULL` (default) keeps the existing rule: the range of the original
  run together with any range applied afterwards with
  [`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md).
  Use [`list()`](https://rdrr.io/r/base/list.html) to check no ranges in
  the new run.

- ellmer_params:

  Optional named list of model settings such as temperature, e.g.
  `list(temperature = 0.2)` (see
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).
  `NULL` (default) keeps the existing settings; settings for single
  models are kept only for models that are still in the run.

- provider, host_url:

  Optional service and server address for the new run (see
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).
  `NULL` (default) keeps the existing ones; server addresses given per
  model are kept only for models that are still in the run. A new
  `provider` without `host_url` uses that provider's default address,
  not the stored address of the old one.

- strip_items:

  Optional `TRUE` or `FALSE`: whether the item texts are left out of the
  new run's result (see
  [`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md)).
  `NULL` (default) does the same as the existing result: if its items
  were removed, they are removed from the new run too.

- checkpoint:

  Settings for saving the progress of the new run, created with
  [`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md),
  e.g. `checkpoint_options(dir = "checkpoints/extension")` (see
  Details). Default
  [`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md):
  nothing is saved. The retry settings are taken from the original run.

- verbose:

  `TRUE` or `FALSE`. If `TRUE` (default), a progress bar and messages
  are shown during the new run.

- ...:

  Further arguments passed to
  [`ellmer::chat()`](https://ellmer.tidyverse.org/reference/chat-any.html)
  for the new run, e.g. an API key (see Details). They replace stored
  options of the same name.

## Value

A `sim_result` object with the rows of the existing result and of the
new run, told apart by the `simulation_id` column. Existing
`simulation_id` values are kept.

## Details

Every argument you leave at `NULL` is taken from the existing result.
For example, `extend_simulation(res, models = "qwen3:8b")` runs the same
prompt, items, factors and iterations with a new model. Settings that
are not arguments here (retries, waiting times, call order, energy
tracking, shortening of long factor levels) are always taken from the
existing result.

The new run is a separate run with its own new seeds (the random
starting values of the models; see `seeds` in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).
It does not repeat or continue the calls of the existing result.

The two runs are joined with
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md).
The column `simulation_id` tells them apart: `"simulation_1"` for the
existing result and `"simulation_2"` for the new run.

**Extending several times.** You can extend an extended result again.
The new run then starts from the settings of the most recent run, and
gets the next number, e.g. `"simulation_3"`.

**Checkpoints.** A checkpoint is a file in which partial results are
saved during a run. If you set a checkpoint folder and the new run is
interrupted, call `extend_simulation()` again with the same arguments
and the same `checkpoint`: the new run continues where it stopped
instead of starting over.

**API keys and other credentials.** Credentials (API keys, tokens,
passwords, authentication headers) are never stored in a result. Pass
them again through `...`, or set them as environment variables (e.g.
`OPENAI_API_KEY`), which `ellmer` reads by itself. Other options you
passed through `...` in the original run (e.g. `api_args`) are stored
and reused.

**Item numbers.** `item_id` numbers the items within each run. If the
new run uses different `items`, `item_id = 1` can mean a different item
in each run, so compare items within a run or by their text.

## See also

[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
to join results that already exist, without running anything;
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
to finish a run that was interrupted.

## Examples

``` r
if (FALSE) { # \dontrun{
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5.",
  items = c("Item A", "Item B", "Item C"),
  models = "llama3.1:8b",
  system_prompt = "You are a helpful rater."
)
result <- llm_simulation(design, iterations = 2, provider = "ollama",
    response_schema = ellmer::type_object(rating = ellmer::type_integer()))

# Same setup, a second run with 5 iterations
extended <- extend_simulation(result, iterations = 5)
summary(extended)
} # }
```
