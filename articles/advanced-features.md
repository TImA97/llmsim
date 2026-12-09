# Advanced Features

This vignette covers advanced topics for experienced `llmsim` users:
checkpointing and resume, retry configuration, per-model parameters,
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md),
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md),
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md),
[`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md),
[`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md),
and the `delay` parameter.

*This vignette assumes familiarity with the basics covered in the
“Getting Started” vignette.*

## Setup

The examples below build on the objects defined in the “Getting Started”
vignette. If you are reading this vignette standalone, run the following
to set up the required variables:

``` r

library(llmsim)
library(ellmer)

items <- c(
  "hit rock bottom",
  "bite the bullet",
  "break the ice",
  "spill the beans",
  "let the cat out of the bag",
  "on the fence",
  "once in a blue moon",
  "kick the bucket",
  "beat around the bush",
  "cut corners",
  "in a nutshell",
  "sooner or later",
  "pros and cons",
  "wild goose chase",
  "the ball is in your court",
  "throw in the towel",
  "a blessing in disguise",
  "better late than never",
  "piece of cake",
  "under the weather"
)

# paste0() joins the pieces without a separator: each piece ends with its own
# space, and so do the non-empty example levels, so the empty level leaves
# no double space
prompt <- paste0(
  "Could you please rate how reading the following multi-word expression makes a person feel. ",
  "Use a scale from 1 to 9, where 1 means very negative, bad and 9 means very positive, good. ",
  "{{example}}",
  "The expression is: {{item}}. ",
  "Only answer a number from 1 to 9. Please limit your answer to numbers."
)

factors <- list(
  example = c(
    no_example = "",
    lower_anchor = "Examples of words that would get a rating of 1 are pedophile, AIDS, and wreck. ",
    upper_anchor = "Examples of words that would get a rating of 9 are vacation, fantastic, and laugh. ",
    both_anchors = "Examples of words that would get a rating of 1 are pedophile, AIDS, and wreck. Examples of words that would get a rating of 9 are vacation, fantastic, and laugh. "
  )
)

design <- create_design(
  prompt = prompt,
  items = items,
  models = c("gemma3:4b", "gemma3:12b", "llama3.1:8b"),
  system_prompt = "",
  factors = factors
)

schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating on a scale of 1 to 9")
)
```

Examples that work with an existing result use the run of the “Getting
Started” vignette (it needs a running Ollama server with the three
models; with 4,800 calls it can take an hour or more, so use
`iterations = 2` for a quick try):

``` r

results <- llm_simulation(
  design = design,
  iterations = 20,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  value_range = list(rating = c(1, 9)),
  ellmer_params = list(temperature = 1),
  max_text_length = 20,
  call_order = "grid",
  checkpoint = checkpoint_options(dir = "checkpoints/getting-started")
)
```

The result of this run ships with the package as `example_sim`. Examples
below that only work with an existing result use it, so they run without
a model; examples that make new calls need Ollama:

``` r

results <- example_sim
```

## Checkpointing and Resume

When you set a folder with `checkpoint = checkpoint_options(dir = ...)`,
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
saves partial results to disk after every `interval` calls (default 50),
and also when the run stops because of an error or a manual cancellation
(Esc / Ctrl-C). If R itself crashes, the calls since the last periodic
save are lost, so choose a smaller `interval` for slow or expensive
calls. After an interruption, call
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
again with the same arguments and checkpoint directory (in the same or a
new R session). The package validates a hash of the call arguments and
resumes from the interrupted position.

``` r

results <- llm_simulation(
  design = design,
  iterations = 10,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  checkpoint = checkpoint_options(dir = "my_checkpoint_dir", interval = 5,
                                  cleanup = FALSE)
)
```

Setting `cleanup = FALSE` preserves the checkpoint file even after a
successful run, which is useful for debugging or for manual inspection
of the raw results. By default (`TRUE`), checkpoints are deleted on
success to avoid accumulating stale files.

The checkpoint file stores: - All completed results (data frame) - The
full seed array for reproducibility - The position of the next call to
run - A hash of the original call arguments for consistency validation -
The call arguments themselves (used by
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md));
credentials such as API keys are never stored

If you change a call argument that affects the calls (e.g., increase
`iterations`) and try to resume from the same checkpoint, the hash
validation will fail and the package will raise an error. Settings that
only affect pacing or storage (`delay`, `max_text_length`,
`track_energy`, `strip_items`, and `interval` and `cleanup` of the
checkpoint) may be changed when resuming. Use
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
instead when you want to extend a completed run with new parameters.

**Resuming after interrupt:** If you manually cancel a run (e.g., `Esc`
or `Stop` in RStudio), you can resume by simply re-running
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
with the exact same arguments and checkpoint directory. The package will
detect the checkpoint and continue from where it left off:

``` r

# After interrupting the run above, resume in the same or a new R session:
results <- llm_simulation(
  design = design,
  iterations = 10,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  checkpoint = checkpoint_options(dir = "my_checkpoint_dir", interval = 5,
                                  cleanup = FALSE)
)
```

Note: The arguments must match exactly. If the hash validation fails,
check that you haven’t accidentally changed any parameter (including the
order of factor levels or the items vector).

**Resuming with
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md):**
As an alternative to re-running
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md),
you can resume directly from a checkpoint directory with
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md).
It reads the stored call arguments and reconstructs the original run, so
you do not need to re-supply the design, provider, or other arguments:

``` r

# After interrupting the run above, resume in the same or a new R session:
results <- continue_simulation("my_checkpoint_dir")

# Credentials passed via `...` (rather than environment variables) are
# not stored in the checkpoint; in that case, supply them again instead:
# results <- continue_simulation("my_checkpoint_dir", api_key = "sk-...")
```

[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
does not accept a `retry` argument: the retry settings are part of the
checkpoint’s call-argument hash, so they are always taken from the
stored checkpoint. A `retry` supplied through `...` is dropped with a
warning. `interval` and `cleanup` can be changed with
`checkpoint = checkpoint_options(interval = ..., cleanup = ...)`; the
folder is always the one given as first argument.

## Retry Configuration

LLM API calls can fail for transient reasons – network timeouts, rate
limits, or server errors. The package includes built-in retry logic with
exponential backoff:

``` r

results <- llm_simulation(
  design = design,
  iterations = 5,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  retry = retry_options(max_retries = 5, backoff_base = 1, backoff_max = 30)
)
```

[`retry_options()`](https://tima97.github.io/llmsim/reference/retry_options.md)
has three settings:

- `max_retries` – Maximum number of retry attempts per failed call
  (default 3)
- `backoff_base` – Delay in seconds before the first retry (default 5)
- `backoff_max` – Maximum delay cap in seconds (default 60)

The backoff follows the pattern: `backoff_base`, `backoff_base * 2`,
`backoff_base * 4`, …, capped at `backoff_max`. Each retry starts from a
fresh conversation, so a failed attempt does not leak into the next one.

Not all errors are retried. Transient errors (timeouts, rate limits
(HTTP 429), server errors (HTTP 5xx), overloaded servers, connection
failures) are retried. Permanent errors (authentication failures,
unknown model, invalid API key, bad requests) fail immediately to avoid
wasting time on misconfigurations.

Failed calls that exhaust all retries are recorded in the results with
`NA` values and a `failure_reason` column describing the error;
`number_of_retries` records how many retries were made. The simulation
continues – one failure doesn’t stop the entire run – and a warning at
the end summarizes the failures.

## Per-Model Parameters

The `ellmer_params` argument passes sampling parameters to the model via
[`ellmer::params()`](https://ellmer.tidyverse.org/reference/params.html):
`temperature`, `top_p`, `top_k`, `max_tokens`, `stop_sequences`,
`reasoning_effort`, and others (see
[`?ellmer::params`](https://ellmer.tidyverse.org/reference/params.html)).
Other names are passed to the provider as extra request fields (for
provider-specific options such as OpenRouter’s `top_a`); a name that
looks like a typo of a standard parameter (e.g. `tempreature`) gives a
warning, so check your console output.

Entries whose value is a plain value apply to all models. To set
parameters for one model, add an entry named exactly like the model,
whose value is a list; it overrides the global values for that model:

``` r

# temperature 0.7 for all models; llama gets a larger token budget
ellmer_params <- list(
  temperature = 0.7,
  "gemma3:4b" = list(max_tokens = 100),
  "gemma3:12b" = list(max_tokens = 100),
  "llama3.1:8b" = list(max_tokens = 500)
)

results <- llm_simulation(
  design = design,
  iterations = 3,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  ellmer_params = ellmer_params
)
```

`temperature` is accepted in `ellmer_params` (globally or per model) and
should be numeric and in `[0, 2]`; it is recorded in the `temperature`
column of the results. An out-of-range value only triggers a warning —
it is passed through to the backend, which may clamp or reject it. Note
that `seed` specified in `ellmer_params` is always overridden by the
simulation-level seed generation.

## Response Schema Customization

The `response_schema` argument accepts an
[`ellmer::type_object()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
with typed fields. More complex schemas produce richer output:

``` r

complex_schema <- ellmer::type_object(
  rating = ellmer::type_integer("Overall rating on a scale of 1 to 9"),
  confidence = ellmer::type_integer("Confidence in the rating, 1 to 5"),
  reasoning = ellmer::type_string("Brief explanation for the rating"),
  category = ellmer::type_enum(c("negative", "neutral", "positive"),
                               "Emotional category that fits best"),
  keywords = ellmer::type_array(ellmer::type_string(), "Words that drove the rating")
)
```

Schema fields become columns in the result data frame, with the declared
type: integer, double, logical, or character (strings and enums). Array
and object fields are stored as JSON text (e.g. `["grief","loss"]`);
convert them with
[`jsonlite::fromJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html)
when needed. Fields marked `required = FALSE` are `NA` when the model
leaves them out. If a model returns a value that cannot be converted to
the declared type (e.g. `"seven"` for an integer), the value is `NA` and
`failure_reason` explains why. For failed or invalid calls,
`failure_response` holds the model’s answer exactly as returned, which
shows whether the model ignored the schema, added text around the JSON,
or misunderstood the task. Use
[`missingness_report()`](https://tima97.github.io/llmsim/reference/missingness_report.md)
to identify which model-condition combinations have high rates of
missing fields.

Schema field names must not repeat a built-in result column (`model`,
`seed`, `iteration`, …) or a factor name.

With several numeric fields,
[`aggregate_simulation()`](https://tima97.github.io/llmsim/reference/aggregate_simulation.md)
summarizes all of them; `cols` selects the ones you need, e.g. for a run
with `complex_schema`:

``` r

aggregate_simulation(results, group_by = "model", cols = "confidence")
```

### Valid ranges for numeric answers

The schema types make sure that `rating` is a whole number, but not that
it lies on the scale. `value_range` declares the valid range of each
numeric field as `c(minimum, maximum)`; both bounds are valid, and `NA`
leaves one end open:

``` r

results <- llm_simulation(design, iterations = 10,
  response_schema = complex_schema,
  value_range = list(rating = c(1, 9), confidence = c(1, 5))
)
```

A value outside its range becomes `NA` and is therefore left out of all
analyses. `failure_reason` records the rejected value
(e.g. `Field 'rating': 12 is outside the value range 1 to 9`),
`failure_response` keeps the model’s answer, and the other fields of the
call (here `reasoning`, `category`, …) are kept. Calls are not repeated:
with the same seed, a model usually gives the same answer again. Only
[`type_integer()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
and
[`type_number()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
fields can be checked; for text answers,
[`type_enum()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
already rejects values that are not in its list.

The range is stored with the run:
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md),
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md)
and
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
use it as well (pass `value_range = list()` to
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
to switch it off). To check a result after the run, e.g. with a range
you decided on later:

``` r

# The example run already used c(1, 9); a stricter range rejects more answers
stricter <- apply_value_range(results, list(rating = c(2, 8)))
#> apply_value_range(): 114 values are outside the value range; set to NA, with the original value recorded in failure_reason.
missingness_report(stricter, group_by = "model")   # column n_out_of_range
#>         model    n n_na n_out_of_range  na_rate flagged
#> 1   gemma3:4b 1600   50             50 0.031250   FALSE
#> 2  gemma3:12b 1600   47             47 0.029375   FALSE
#> 3 llama3.1:8b 1600   19             19 0.011875   FALSE
```

[`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md)
can only make a result stricter: a value that is already `NA` stays
`NA`. The rule in force (run-time range and later checks combined) is in
the result’s `metadata$value_range`, and
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
applies it to the new calls:

``` r

stricter$metadata$value_range
#> $rating
#> [1] 2 8
```

## The Delay Parameter

When making many sequential API calls, some rate-limited providers
benefit from a small delay between requests:

``` r

# Set the API key for this session (replace with your own key), or put it in
# .Renviron, e.g. with usethis::edit_r_environ()
Sys.setenv(OPENAI_API_KEY = "sk-...")

# OpenAI models have their own names, so the design needs them
design_openai <- create_design(
  prompt = prompt,
  items = items,
  models = "gpt-4.1-nano",
  system_prompt = "",
  factors = factors
)

results_openai <- llm_simulation(
  design = design_openai,
  iterations = 5,
  provider = "openai",
  response_schema = schema,
  delay = 0.5
)
```

The `delay` argument (in seconds) inserts a pause between each LLM call.
This is useful for staying within rate limits on shared or free-tier API
endpoints. The default is `0` (no delay).

## Show Errors During Execution

By default, errors are captured and logged but not printed. Setting
`show_errors = TRUE` displays error details immediately when they occur,
which is helpful for debugging prompt or schema issues:

``` r

results <- llm_simulation(
  design = design,
  iterations = 3,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  show_errors = TRUE
)
```

## Which Function After a Run?

Several functions start from an existing run. They differ in the seeds
they use and in whether the new calls end up in the same result:

| Situation | Use | Seeds | Result |
|----|----|----|----|
| The run stopped (error, Ctrl-C, crash) | [`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md) with the checkpoint folder, or the same [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md) call again | original | the same run, completed |
| Check whether a finished run reproduces | `replicate_simulation(seeds = "same")` | original | separate new result |
| Check whether the conclusions hold with new random draws | [`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md) | new | separate new result |
| Add iterations, items, models or conditions | [`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md) | new | original + new calls in one result |
| Put existing results into one object | [`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md) | (no new calls) | one result |

Use
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
only for an interrupted run:
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
starts a new run and does not use the checkpoint. The sections below
describe each function;
[`?llmsim`](https://tima97.github.io/llmsim/reference/llmsim-package.md)
has the same overview in R’s help.

## Extending a Simulation

Function
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
re-runs a simulation with modified parameters and combines the new
results with the original ones. This is useful when you want to add more
items, test additional models, or increase iterations without re-running
what you already have:

``` r

# Extend with more iterations
extended <- extend_simulation(results, iterations = 10)

# Extend with additional items
extended <- extend_simulation(results, items = c(items, "new item 1", "new item 2"))

# Extend with a different temperature
extended <- extend_simulation(results, ellmer_params = list(temperature = 0.5))

# Extend with additional models
extended <- extend_simulation(results, models = c("gemma3:4b", "gemma3:12b", "llama3.1:8b", "mistral:7b"))
```

With Ollama, a new model must be installed first
(`ollama pull mistral:7b` in a terminal).
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
and
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
check every model before the first call, so a model that is missing or
misspelled stops the run at once.

All original settings (provider, host URL, retry configuration, response
schema) are preserved. Only the parameters you explicitly override
change. Besides `iterations`, `items`, `ellmer_params` and `models`, you
can override `prompt`, `system_prompt`, `factors`, `response_schema`,
`value_range`, `provider` and `host_url`.

The function works by extracting the original call arguments from the
`sim_result` metadata, applying your overrides, running the new
simulation, and combining both via
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md).

## Combining Simulations

Function
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
merges two or more `sim_result` objects into a single result. The
objects below are assumed to be separate simulation results (e.g., from
runs with different models or items):

``` r

# Example: combine results from separate runs
# Run the same design with different models / temperatures
design_a <- create_design(prompt = prompt, items = items, factors = factors,
                          models = "gemma3:4b", system_prompt = "")
design_b <- create_design(prompt = prompt, items = items, factors = factors,
                          models = "gemma3:4b", system_prompt = "")
design_c <- create_design(prompt = prompt, items = items, factors = factors,
                          models = "mistral:7b", system_prompt = "")

results_a <- llm_simulation(design_a, iterations = 2, provider = "ollama",
                            host_url = "http://localhost:11434", response_schema = schema)
results_b <- llm_simulation(design_b, iterations = 2, provider = "ollama",
                            host_url = "http://localhost:11434", response_schema = schema,
                            ellmer_params = list(temperature = 0.5))
results_c <- llm_simulation(design_c, iterations = 2, provider = "ollama",
                            host_url = "http://localhost:11434", response_schema = schema)

combined <- combine_simulations(results_a, results_b, results_c)
print(combined)
summary(combined)

# Name the runs instead of numbering them
combined <- combine_simulations(results_a, results_b, results_c,
                                names = c("gemma", "gemma_t05", "mistral"))
```

Each original result is tagged with a `simulation_id` column so you can
trace which run produced which row. By default the runs are numbered
(`simulation_1`, `simulation_2`, …); `names` gives them names of your
choice. The metadata is merged, preserving call arguments, seeds, and
timing information from all inputs.

Combined results can be combined again – the function handles chained
combinations by recursively flattening nested structures. New runs
always receive unique `simulation_id` values: the automatic
`"simulation_<n>"` sequence continues over the IDs already present in
all inputs (and an input whose IDs collide with an earlier input’s is
renumbered), so a combined result never contains duplicate
`simulation_id` values.

If the individual results have incompatible columns (e.g., different
response schemas), use `force_join = TRUE` to perform a full join.
Missing columns are filled with `NA`. Note that the managed
`simulation_id` column itself is not part of this comparison, so
combining a fresh result with an already-combined one works without
`force_join`.

## Simulation Archives

Function
[`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md)
saves a complete `sim_result` into a portable `.tar.gz` archive. See the
**Getting Started** vignette for a basic example; this section covers
additional details.

``` r

# Create a simulation archive (here in a temporary folder)
archive_file <- file.path(tempdir(), "my_experiment.tar.gz")
archive_simulation(results, path = archive_file)

# Reload it later or on another machine
loaded <- read_simulation_archive(archive_file)
#> Warning: Result was created with llmsim 0.1.1 and ellmer 0.5.0; installed are llmsim 0.1.1 and
#> ellmer 0.5.2. Results of new calls may differ.
loaded
#> sim_result object
#>   Number of conditions : 240
#>   Rows                 : 4800
#>   Columns              : 18
#>   Models               : gemma3:4b, gemma3:12b, llama3.1:8b
#>   Items                : 20
#>   Factors:
#>     example: 4 levels: no_example, lower_anchor, upper_anchor, both_anchors
#>   Iterations           : 20
#>   Total failed calls   : 2 of 4800 (0.0%); see failure_reason, failure_response
#>     outside value_range: 2 of these 2
#>   Duration             : 1689.2 seconds
#>   Energy               : 0.0933 kWh
```

The archive contains: - The full `sim_result` object (as `.rds`) - Call
configuration (as `config.json`) - Seeds (as `.rds`) - Session
information (R version, package versions, OS details) - The prompt
template - The response schema (as `.rds`)

When loading an archive created with a different version of `llmsim`, a
warning is issued about the version mismatch.

## Redacting Item Text

When the stimuli are confidential or copyrighted and must not persist in
a saved result, `.rds` file, or simulation archive, redact them with
`strip_items = TRUE`:

``` r

# Redact at run time: the returned sim_result no longer stores the item text
redacted <- llm_simulation(design, iterations = 2, provider = "ollama",
                           response_schema = schema, strip_items = TRUE)
```

``` r

# Or redact an existing result post-hoc (idempotent)
redacted <- remove_items(results)
redacted$metadata$call_args$items   # NULL: the item texts are gone
#> NULL
```

Result rows only ever carry the integer `item_id` index, so the data
itself is unaffected. The item count is recorded in `metadata$n_items`
and shown by [`print()`](https://rdrr.io/r/base/print.html) /
[`summary()`](https://rdrr.io/r/base/summary.html).

What still works after redacting:

- `join_criterion(by = "item_id")` and any `item_id`-keyed analysis
- [`aggregate_simulation()`](https://tima97.github.io/llmsim/reference/aggregate_simulation.md),
  [`boot_means()`](https://tima97.github.io/llmsim/reference/boot_means.md),
  [`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
  on combined results with matching item counts
- [`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md)
  — it warns that the archive is not reproducible without the items

What requires supplying the items via their `items` argument:

- [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
  with the default `by = "item_text"` (or
  `by = "item_text", items = ...`)
- `extend_simulation(items = ...)` — a redacted base inherits redaction
  for the extended run, so the combined result stays item-analyzable
- `replicate_simulation(items = ...)`
- [`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
  needs no help: the checkpoint retains the items (and the `strip_items`
  setting), so resuming a redacted run keeps the redaction

## Replicating Simulations

Function
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md)
re-runs a simulation from a `sim_result` object:

``` r

# Same calls, same seeds: does the run reproduce?
same <- replicate_simulation(results, seeds = "same")

# New seeds: do the conclusions hold?
replicated <- replicate_simulation(results)

# New seeds and a different number of iterations
replicated_40 <- replicate_simulation(results, iterations = 40)
```

`seeds = "same"` repeats exactly the original calls, so it needs the
original number of iterations; with a different `iterations`, new seeds
are used. Unlike
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md),
this creates a fresh run – it does not combine with the original
results. Credentials passed through `...` in the original run are not
stored; pass them again (or use environment variables).

The function extracts the original design from the `sim_result`
metadata. A version mismatch warning is issued if the package version
has changed since the original run.

## Cost Summary

Function
[`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md)
provides detailed cost and resource usage breakdowns:

``` r

# Per-model cost summary
cost_summary(results)
#> Cost summary
#>   group                 n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b               1,600            0     16,088      14,400          NA         NA     0.0220kWh     403.2s      0.3s
#>   gemma3:12b              1,600            0     16,088      27,774          NA         NA     0.0486kWh     633.1s      0.4s
#>   llama3.1:8b             1,600            0      3,850      15,476          NA         NA     0.0227kWh     385.1s      0.2s
#>   Total                   4,800            0     36,026      57,650          NA         NA     0.0933kWh    1421.4s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Extrapolated costs (Total x factor)
#>   factor                n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   2x                      9,600            0     72,052     115,300          NA         NA     0.1866kWh    2842.8s      0.3s
#>   5x                     24,000            0    180,130     288,250          NA         NA     0.4664kWh    7107.1s      0.3s
#>   10x                    48,000            0    360,260     576,500          NA         NA     0.9328kWh   14214.1s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1689.2 seconds

# Group by model and experimental factor
cost_summary(results, group_by = c("model", "example"))
#> Cost summary
#>   group                       n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b / no_example          400            0      3,632       3,600          NA         NA     0.0055kWh     102.5s      0.3s
#>   gemma3:4b / lower_anchor        400            0      4,032       3,600          NA         NA     0.0054kWh      99.4s      0.2s
#>   gemma3:4b / upper_anchor        400            0      4,012       3,600          NA         NA     0.0055kWh     100.2s      0.3s
#>   gemma3:4b / both_anchors        400            0      4,412       3,600          NA         NA     0.0055kWh     101.1s      0.3s
#>   gemma3:12b / no_example         400            0      3,632       6,657          NA         NA     0.0121kWh     155.4s      0.4s
#>   gemma3:12b / lower_anchor       400            0      4,032       7,253          NA         NA     0.0126kWh     163.4s      0.4s
#>   gemma3:12b / upper_anchor       400            0      4,012       6,511          NA         NA     0.0114kWh     150.9s      0.4s
#>   gemma3:12b / both_anchors       400            0      4,412       7,353          NA         NA     0.0125kWh     163.3s      0.4s
#>   llama3.1:8b / no_example        400            0        984       3,708          NA         NA     0.0057kWh      95.7s      0.2s
#>   llama3.1:8b / lower_anchor      400            0        956       4,046          NA         NA     0.0057kWh      96.5s      0.2s
#>   llama3.1:8b / upper_anchor      400            0        945       3,792          NA         NA     0.0056kWh      95.9s      0.2s
#>   llama3.1:8b / both_anchors      400            0        965       3,930          NA         NA     0.0058kWh      96.9s      0.2s
#>   Total                         4,800            0     36,026      57,650          NA         NA     0.0933kWh    1421.4s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------------
#> 
#> Extrapolated costs (Total x factor)
#>   factor                n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   2x                      9,600            0     72,052     115,300          NA         NA     0.1866kWh    2842.8s      0.3s
#>   5x                     24,000            0    180,130     288,250          NA         NA     0.4664kWh    7107.1s      0.3s
#>   10x                    48,000            0    360,260     576,500          NA         NA     0.9328kWh   14214.1s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1689.2 seconds

# Custom extrapolation factors
cost_summary(results, extrapolate = c(3, 10, 20))
#> Cost summary
#>   group                 n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b               1,600            0     16,088      14,400          NA         NA     0.0220kWh     403.2s      0.3s
#>   gemma3:12b              1,600            0     16,088      27,774          NA         NA     0.0486kWh     633.1s      0.4s
#>   llama3.1:8b             1,600            0      3,850      15,476          NA         NA     0.0227kWh     385.1s      0.2s
#>   Total                   4,800            0     36,026      57,650          NA         NA     0.0933kWh    1421.4s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Extrapolated costs (Total x factor)
#>   factor                n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   3x                     14,400            0    108,078     172,950          NA         NA     0.2798kWh    4264.2s      0.3s
#>   10x                    48,000            0    360,260     576,500          NA         NA     0.9328kWh   14214.1s      0.3s
#>   20x                    96,000            0    720,520   1,153,000          NA         NA     1.8656kWh   28428.2s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1689.2 seconds

# Skip extrapolation
cost_summary(results, extrapolate = NULL)
#> Cost summary
#>   group                 n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b               1,600            0     16,088      14,400          NA         NA     0.0220kWh     403.2s      0.3s
#>   gemma3:12b              1,600            0     16,088      27,774          NA         NA     0.0486kWh     633.1s      0.4s
#>   llama3.1:8b             1,600            0      3,850      15,476          NA         NA     0.0227kWh     385.1s      0.2s
#>   Total                   4,800            0     36,026      57,650          NA         NA     0.0933kWh    1421.4s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1689.2 seconds
```

The output includes: - Per-group call counts, token usage
(input/output), costs, and durations - A total row aggregating across
all groups - An extrapolation table showing projected costs for
scaled-up runs - Wall-clock execution time

## Energy and Emissions Tracking

Pass `track_energy = "on"` to measure energy consumption with
[codecarbon](https://github.com/mlco2/codecarbon) (requires a Python
environment). The total appears in
[`print()`](https://rdrr.io/r/base/print.html),
[`summary()`](https://rdrr.io/r/base/summary.html), and
[`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md):

``` r

results_energy <- llm_simulation(design, iterations = 2, provider = "ollama",
                                 host_url = "http://localhost:11434",
                                 response_schema = schema,
                                 track_energy = "on")
```

The example run measured energy as well (`track_energy = "auto"` with
local models). The total is shown by
[`print()`](https://rdrr.io/r/base/print.html) and
[`summary()`](https://rdrr.io/r/base/summary.html), the total per group
by
[`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md)
(see above), and the measured blocks are stored in the metadata:

``` r

head(results$metadata$energy_blocks)
#>   block     model first_call last_call n_calls  seconds   energy_kwh
#> 1     1 gemma3:4b          1        50      50 15.95941 0.0007420252
#> 2     2 gemma3:4b         51       100      50 13.83091 0.0006625178
#> 3     3 gemma3:4b        101       150      50 14.01455 0.0006681571
#> 4     4 gemma3:4b        151       200      50 13.74028 0.0006570951
#> 5     5 gemma3:4b        201       250      50 15.12846 0.0007188563
#> 6     6 gemma3:4b        251       300      50 13.92563 0.0006828239
```

How energy is measured: codecarbon needs about 1.5 seconds to measure a
stretch of calls, so measuring every call separately would slow a long
run down considerably. `llmsim` therefore measures **blocks** of
consecutive calls. A block ends at each checkpoint save (every
`interval` calls of
[`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md)),
when the next call uses a different model, and at the end of the run.
The measured blocks are stored in `results$metadata$energy_blocks`;
these are the actual measurements.

The column `energy_kwh_share` gives each call a share of its block’s
energy, in proportion to how long the call took. These shares are
**estimates**, not measurements of individual calls. They add up to the
measured blocks, so energy totals per model are exact, while values per
condition, item or single call within a model are approximations. With
`call_order = "random"`, blocks contain calls of several models (shown
as model `"mixed"`), so per-model totals are approximate as well. If you
do not need energy figures, `track_energy = "off"` avoids the
measurement overhead entirely.

Notes:

- `track_energy` accepts `"on"`, `"off"`, or `"auto"` (default).
  `"auto"` enables tracking only when the model runs locally (Ollama, LM
  Studio, or a local `openai_compatible` host), since energy attributed
  to remote inference includes network overhead that is not attributable
  to the call.
- If codecarbon is unavailable, a warning is issued and
  `energy_kwh_share` is `NA`.
- For remote providers with `track_energy = "on"`, a message notes that
  the measurement reflects local hardware overhead only (e.g., the R
  session), not the inference servers.

## Factor Level Slimming

Long factor levels (e.g., multi-sentence instructions) can make result
data frames difficult to read and large. By default,
`max_text_length = 20` replaces factor levels exceeding 20 characters
with short identifiers (e.g., `example_1`). Long system prompts are
shortened the same way: named system prompts
(`system_prompt = c(neutral = "", expert = "You are ...")`) keep their
names as labels, unnamed ones become `system_prompt_1`,
`system_prompt_2`, … .

When factor levels are provided as a **named vector**, those names are
used as IDs instead of generating short identifiers. This lets you
supply meaningful labels without the text-length penalty:

``` r

# Named levels, as in the setup above: the names are used as IDs regardless of length
factors <- list(
  example = c(
    no_example = "",
    lower_anchor = "Examples of words that would get a rating of 1 are pedophile, AIDS, and wreck. ",
    upper_anchor = "Examples of words that would get a rating of 9 are vacation, fantastic, and laugh. ",
    both_anchors = "Examples of words that would get a rating of 1 are pedophile, AIDS, and wreck. Examples of words that would get a rating of 9 are vacation, fantastic, and laugh. "
  )
)
```

If no names are provided, the fallback generates IDs like `example_1`,
`example_2`, etc.

``` r

# Increase threshold to preserve longer factor levels
results <- llm_simulation(
  design = design,
  iterations = 3,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  max_text_length = 100
)

# Disable slimming entirely
results <- llm_simulation(
  design = design,
  iterations = 3,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  max_text_length = 0
)
```

The factor mappings allow you to recover the original text even when
slimming is applied:

``` r

results$metadata$factor_mappings
#> $example
#>             id
#> 1   no_example
#> 2 lower_anchor
#> 3 upper_anchor
#> 4 both_anchors
#>                                                                                                                                                                level
#> 1                                                                                                                                                                   
#> 2                                                                                    Examples of words that would get a rating of 1 are pedophile, AIDS, and wreck. 
#> 3                                                                                Examples of words that would get a rating of 9 are vacation, fantastic, and laugh. 
#> 4 Examples of words that would get a rating of 1 are pedophile, AIDS, and wreck. Examples of words that would get a rating of 9 are vacation, fantastic, and laugh.
```

## Provider Configuration

The `provider` argument accepts any provider name recognized by
`ellmer`. Common values include `"ollama"`, `"openai"`, `"anthropic"`,
`"google_gemini"`, `"groq"`, and `"openrouter"`.

### OpenAI-compatible servers

Many services and self-hosted solutions expose an OpenAI-compatible API
at `/v1/chat/completions`. For any such server — vLLM, SGLang, LM
Studio, an OpenAI proxy, or a custom deployment — set
`provider = "openai_compatible"` and point `host_url` to the server base
URL:

``` r

# Replace the model name and the URL with those of your server
design_server <- create_design(
  prompt = prompt,
  items = items,
  models = "meta-llama/Llama-3.1-8B-Instruct",
  system_prompt = "",
  factors = factors
)

results_server <- llm_simulation(
  design = design_server,
  iterations = 2,
  provider = "openai_compatible",
  host_url = "http://your_url/v1",
  response_schema = schema
)
```

The `"lmstudio"` provider uses ’ellmer’s own LM Studio provider (built
on the OpenAI-compatible one); the model must be listed in LM Studio,
and `host_url` works with or without the `/v1` path. When using
`"openai_compatible"` directly, make sure your `host_url` includes the
`/v1` path.

### Extra arguments (`...`)

Arguments that
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
does not know are passed on to
[`ellmer::chat()`](https://ellmer.tidyverse.org/reference/chat-any.html),
which connects to the model. This is how you give an API key directly
(`api_key = ...`) or add options of the provider’s API
(`api_args = list(...)`). Credentials are never stored in results,
checkpoints or simulation archives; other options are stored and reused
by
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md),
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md)
and
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
(see
[`?llmsim`](https://tima97.github.io/llmsim/reference/llmsim-package.md),
section “Extra arguments”).

A name that is close to an argument of
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
is probably a typo and gives a warning, because it would otherwise be
passed on to
[`ellmer::chat()`](https://ellmer.tidyverse.org/reference/chat-any.html)
without effect:

``` r

llm_simulation(design, iterations = 2, response_schema = schema,
               checkpoint_dri = "checkpoints")
#> Warning: 'checkpoint_dri' is not an argument of llm_simulation() but
#> closely matches 'checkpoint_dir'. Did you mean 'checkpoint_dir'?
```

### Mixing providers

A model name can carry its provider as a prefix, `"provider/model"`,
overriding the `provider` argument for that model. This lets you compare
local and cloud models in a single run:

``` r

design_mixed <- create_design(
  prompt = prompt,
  items = items,
  models = c("ollama/gemma3:4b", "openai/gpt-4.1-nano"),
  system_prompt = "",
  factors = factors
)

results_mixed <- llm_simulation(
  design = design_mixed,
  iterations = 2,
  response_schema = schema,
  call_order = "random"
)
results_mixed$metadata$endpoints
```

`metadata$endpoints` records the provider and address of each model; for
Ollama models also the exact version (digest), size and quantization.
For the example run:

``` r

results$metadata$endpoints[, c("model", "provider", "base_url", "parameter_size", "quantization")]
#>         model provider               base_url parameter_size quantization
#> 1   gemma3:4b   ollama http://localhost:11434           4.3B       Q4_K_M
#> 2  gemma3:12b   ollama http://localhost:11434          12.2B       Q4_K_M
#> 3 llama3.1:8b   ollama http://localhost:11434           8.0B       Q4_K_M
```

A prefix only counts as a provider if it names an `ellmer` provider
(`ollama`, `openai`, `anthropic`, `google_gemini`, `openrouter`, …, or
`lmstudio`). Other model names that contain `/`, such as LM Studio’s
`"qwen/qwen3-8b"`, are passed to the `provider` as they are.

Routers and OpenAI-compatible servers are an exception: with
`provider = "openrouter"`, `"lmstudio"`, `"openai_compatible"` or
`"vllm"`, model IDs like `"openai/gpt-oss-20b"` or
`"deepseek/deepseek-r1"` name the model’s vendor, so they are always
used as they are and never sent to OpenAI or DeepSeek directly. To mix
such a server with other providers, use a direct provider as `provider`
and prefix the server’s models with its name,
e.g. `models = c("ollama/llama3.1:8b", "openrouter/openai/gpt-4o-mini")`
with `provider = "ollama"`.

A single `host_url` applies to the models of the default `provider`
only; models with a different provider prefix use that provider’s
standard endpoint (Ollama: `OLLAMA_BASE_URL` or
`http://localhost:11434`; LM Studio: `LMSTUDIO_BASE_URL` or
`http://localhost:1234`; cloud providers: their public API). To send
models to different servers, name the URLs by model:

``` r

results <- llm_simulation(
  design = design_mixed,
  iterations = 2,
  response_schema = schema,
  host_url = c("ollama/gemma3:4b" = "http://gpu-server:11434")
)
```

`results$metadata$endpoints` records the provider and URL used for each
model. Set API keys through environment variables
(e.g. `OPENAI_API_KEY`) rather than `...` when mixing providers, since
arguments in `...` are passed to every model.

## Call Order

By default, calls run in the order of the condition grid: one model
after another, and within a model all iterations of a condition back to
back. Anything that changes during a long run – server load, rate
limiting, a provider updating its model – then lines up with the
conditions that happened to run at that time. Set `call_order` to spread
the calls over time:

- `"random_within_model"` shuffles the calls within each model; models
  still run one after another. Use this for local backends, where
  switching models means reloading them.
- `"random"` shuffles all calls. Use this for cloud APIs.

``` r

results_shuffled <- llm_simulation(design, iterations = 5, provider = "ollama",
                                   response_schema = schema,
                                   call_order = "random_within_model")
results_shuffled$metadata$run_order   # grid positions in the order they were run
```

The order is derived from the seeds, so it is reproducible, and a
resumed run continues in the same order. Results are always returned in
grid order; `iteration_start_time` records when each call was made, so
you can check for time trends.

## Customizing Plots

The plot functions have arguments for the most common changes; the
examples use the example data. First the criterion is joined:

``` r

joined <- join_criterion(results, example_criterion,
                         key_col = "item_text", add_cols = "gold_rating")
```

**Colors and order of the groups.** `model`, `system_prompt` and the
factor columns of a result are R factors whose levels follow the order
of the design, so plots and tables show the models in the order you gave
them (here `gemma3:4b`, `gemma3:12b`, `llama3.1:8b`). Colors are
assigned in this order; a named `colors` vector assigns them by value
instead, so the order does not matter. To use another order, change the
levels in the data you plot,
e.g. `joined$data$model <- factor(joined$data$model, levels = c("llama3.1:8b", "gemma3:4b", "gemma3:12b"))`.

``` r

plot_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = "model",
  colors = c("gemma3:4b" = "purple", "gemma3:12b" = "purple", "llama3.1:8b" = "orange")
)
```

![](advanced-features_files/figure-html/unnamed-chunk-36-1.png)

**Panels.** `facet_by` chooses the columns that split the plot into
panels (one column: panels in rows; two: a grid; three or more: panels
in rows, each titled with all its values), and `color_by` the column
that sets the color; both can only use `group_by` columns. Here
`group_by = c("model", "example")` (for this data also the default)
gives one line per model and level of `example`; `facet_by = "model"`
puts each model in its own panel and `color_by = "example"` colors the
levels of `example`. A logarithmic x axis and a narrower y range make
the lines easier to tell apart. The plot functions return `ggplot2`
objects, so the panel layout can be changed afterwards, e.g. into one
row:

``` r

plot_boot_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model", "example"),
  facet_by = "model",
  color_by = "example",
  x_scale = "log2",
  y_limits = c(0, 1),
  y_breaks = seq(0, 1, by = 0.2),
  repetitions = 20
) +
  ggplot2::facet_wrap(ggplot2::vars(model), nrow = 1, labeller = ggplot2::label_both)
```

![](advanced-features_files/figure-html/unnamed-chunk-37-1.png)

**x axis of
[`plot_boot_correlations()`](https://tima97.github.io/llmsim/reference/plot_boot_correlations.md).**
`x_scale = "linear"` (default) places the numbers of iterations at their
values, `"log2"` and `"log10"` on a logarithmic scale and
`"categorical"` evenly spaced. Lines with similar values are shifted
slightly sideways so they do not hide each other; `dodge_width = 0`
turns this off.

**Showing only some conditions.** The plot functions have no argument
for a subset; instead, the table or the data is filtered first. Which of
the two depends on whether the other conditions should only be left out
of the plot, or out of the calculation as well.

To leave groups out of the plot only, compute the table with
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
(or
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)),
keep the rows you want and pass them as `boot_correlations_result`. The
plot then shows exactly the numbers of the table. Every column you
filter on must be in the `group_by` of
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md).
The plot reads the grouping from the table, so `group_by` can be left
out there:

``` r

tab <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                         group_by = c("model", "example"),
                         repetitions = 20)
shown <- tab[tab$model != "gemma3:4b" & tab$example == "no_example", ]

plot_boot_correlations(boot_correlations_result = shown, facet_by = "model",
                       x_scale = "log2", y_limits = c(0, 1))
```

![](advanced-features_files/figure-html/unnamed-chunk-38-1.png)

Columns that are not in `group_by` are averaged over: with
`group_by = "model"`, each line is the average across all levels of
`example`. To base the calculation on some conditions only, filter the
rows of the data before the plot computes its values:

``` r

no_example <- joined
no_example$data <- no_example$data[no_example$data$example == "no_example", ]

plot_boot_correlations(no_example, llm_col = "rating", criterion_col = "gold_rating",
                       group_by = "model", facet_by = "model",
                       x_scale = "log2", y_limits = c(0, 1), repetitions = 20)
```

![](advanced-features_files/figure-html/unnamed-chunk-39-1.png)

Filter only the rows of `$data`; the metadata keeps describing the whole
run. Filtering out items is rarely useful here, because each correlation
is computed across the items: fewer items make the correlations less
precise, and below `min_n` items they are missing.

**Other arguments.** `x_label` and `y_label` set the axis titles,
`y_limits` and `y_breaks` the range and labels of the y axis,
`point_size`, `line_width`
([`plot_boot_correlations()`](https://tima97.github.io/llmsim/reference/plot_boot_correlations.md)),
`errorbar_width` and `text_size` the sizes, and `legend_position` where
the legend goes (`"none"` hides it). See the help pages of the plot
functions for all arguments.

**Theme.** The
[`theme_simulation()`](https://tima97.github.io/llmsim/reference/theme_simulation.md)
function provides the minimal theme used by all plots of the package.
Apply it to any `ggplot2` plot:

``` r

library(ggplot2)

ggplot(results$data[!is.na(results$data$rating), ], aes(x = rating)) +
  geom_histogram(binwidth = 1) +
  theme_simulation()
```

![](advanced-features_files/figure-html/unnamed-chunk-40-1.png)

## Error Handling and Verbose Output

The `verbose` argument controls progress messages. When `TRUE`
(default), a progress bar per model (or one bar for all calls with
`call_order = "random"`) shows the share of completed calls and the
estimated time remaining. Set to `FALSE` for silent execution (e.g., in
batch jobs):

``` r

results <- llm_simulation(
  design = design,
  iterations = 5,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  verbose = FALSE
)
```

## Seeds and Reproducibility

Each LLM call gets its own seed. Seeds are stored in two places: the
`seed` column in `sim_result$data` (one seed per row) and the full seed
array in `sim_result$metadata$seeds`. Both are included in simulation
archives.

You can provide your own seed vector via the `seeds` argument in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).
The required length equals the total number of LLM calls: the number of
rows of `design$design` (models × system prompts × items × factor
levels), multiplied by `iterations`. If you pass `NULL` (the default),
seeds are drawn with R’s random number generator, so calling
[`set.seed()`](https://rdrr.io/r/base/Random.html) first makes them
reproducible.

What a seed can and cannot do:

- A seed only takes effect if the provider supports it. Ollama,
  OpenAI-compatible servers (vLLM, LM Studio, …), Gemini and OpenRouter
  do; OpenAI and Anthropic do not. For providers without seed support,
  calls are sent without a seed, their `seed` column is `NA`, and
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  warns once.
- Even with a seed, outputs can differ across hardware, drivers,
  software versions, batch sizes, and model updates. Record the exact
  model versions (e.g. with `ollama show <model>` or the provider’s
  dated model names) together with your results.
- `replicate_simulation(results, seeds = "same")` re-runs the original
  calls with the original seeds – the closest possible reproduction.
  `replicate_simulation(results)` uses new seeds, which tests whether
  your conclusions hold up under new random draws.
