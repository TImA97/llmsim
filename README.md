# llmsim

[![R-CMD-check](https://github.com/TImA97/llmsim/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/TImA97/llmsim/actions/workflows/R-CMD-check.yaml)

Run LLM-based simulation studies. Supply a prompt template with `{{placeholder}}` markers, a set of stimuli items, and a list of experimental factors -- the package crosses all dimensions (models x conditions x items x iterations) and collects structured ratings from any LLM backend via [`ellmer`](https://ellmer.tidyverse.org).

## Installation

**Requires R >= 4.1.0** (the package uses the native pipe `|>` and function shorthand `\(...\)` syntax introduced in R 4.1).

```r
# From GitHub (build_vignettes = TRUE also installs the vignettes)
# install.packages("remotes")
remotes::install_github("TImA97/llmsim", build_vignettes = TRUE)

# Or from a local copy of the repository
devtools::install("llmsim", build_vignettes = TRUE)
```

Building the vignettes needs the packages `knitr` and `rmarkdown` and the program pandoc (included in RStudio). Afterwards, open them with `browseVignettes("llmsim")` or `vignette("getting-started", package = "llmsim")`. Without `build_vignettes = TRUE` the package works, but `vignette()` finds no vignettes.

## Quick Start

```r
library(llmsim)
library(ellmer)

design <- create_design(
  prompt = "Rate how this makes a person feel on a 0-100 scale. {{example}} Expression: {{item}}",
  items  = c("happy day", "dark cloud", "bright smile"),
  factors = list(example = c("", "Examples of 100 are vacation and laugh.")),
  models = c("llama3.1:8b", "gemma3:12b"),
  system_prompt = "You are a helpful assistant."
)

show_prompts(design)   # check the filled prompts before spending any calls

results <- llm_simulation(
  design = design,
  iterations = 3,
  provider = "ollama",
  response_schema = ellmer::type_object(
    rating = ellmer::type_integer("Rating from 0 to 100")
  ),
  checkpoint_dir = "checkpoints/quick-start"
)
results
```

For cloud providers (OpenAI, Anthropic, ...), set the API key as an environment variable, e.g. in `~/.Renviron`:

```r
Sys.setenv(OPENAI_API_KEY = "sk-...")  # or OPENAI_API_KEY=sk-... in .Renviron
```

Avoid passing `api_key = ...` to `llm_simulation()` when a design mixes providers: arguments in `...` are forwarded to every model's chat. Keys passed through `...` are never stored in results, checkpoints or simulation archives.

### Try It Without an LLM

The package ships the result of the run in the getting-started vignette (`vignette("getting-started", package = "llmsim")`): `example_sim`, 4,800 ratings of 20 multi-word expressions by three local models, and `example_criterion`, made-up criterion values for the same expressions. Use them to try the analysis and plotting functions without running a model:

```r
library(llmsim)

example_sim                     
joined <- join_criterion(example_sim, example_criterion,
                         key_col = "item_text", add_cols = "gold_rating")
evaluate_correlations(joined, llm_col = "rating",
                     criterion_col = "gold_rating", group_by = "model")
plot_boot_correlations(joined, llm_col = "rating",
                       criterion_col = "gold_rating", group_by = "model",
                       n_iter = c(1, 2, 5, 10, 20))
```

See `?example_sim` for how the data was made.

### Before your first real run

- Run a pilot (a few items, `iterations = 1`) and look at `results$data$failure_reason` and `failure_response`. A run whose calls fail (wrong model name, missing API key, server not running, answers that do not fit the schema) still completes; it warns at the end and reports `Failed calls` in `print(results)`. Use `show_errors = TRUE` to see failures as they happen.
- Always set `checkpoint_dir` to a stable folder for long runs. Progress is saved every `checkpoint_interval` calls and when the run stops (error or Ctrl-C); resume with `continue_simulation()`.
- Use `call_order = "random_within_model"` (local models) or `"random"` (cloud APIs) so that changes over the course of a run do not line up with your conditions.
- Use `cost_summary(pilot, extrapolate = ...)` to estimate the duration and cost of the full run.

## How It Works

`llm_simulation()` builds a full factorial design from the inputs you give it:

- **Items** -- the stimuli (words, phrases, sentences, etc.) to rate
- **Factors** -- a named list where each element is a vector of level values. Each list element becomes a factor column crossed with all others
- **Models** -- one or more model names (as recognized by your LLM backend)
- **Iterations** -- independent repetitions of the full design via `iterations`

Every combination is called once per iteration. For example, 9 items x 4 factor levels x 2 models x 5 iterations = 360 LLM calls.

### Prompt Templates

The `prompt` argument accepts a string with `{{placeholder}}` markers:

| Placeholder | Description |
|---|---|
| `{{item}}` | The current stimulus item (auto-filled) |
| `{{model}}`, `{{system_prompt}}` | The current model name / system prompt (auto-filled) |
| `{{...}}` | Any other placeholder must match a factor name in `factors` |

You can also load a prompt from a `.md` or `.txt` file by passing the file path as `prompt`. Placeholders are only filled in the prompt, not in system prompts; to vary the system prompt, pass several system prompts as a vector.

### Response Schemas

The model's answer is requested as structured output. Describe the fields you want with an `ellmer` type object and pass it as `response_schema` (without one, `llm_simulation()` warns and asks for a single integer `rating`):

```r
schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating"),
  confidence = ellmer::type_integer("Confidence 1-5")
)
```

Each named field becomes a column in the result data frame, with the declared type (integer, double, logical, or character for strings and `type_enum()`). Array and object fields are stored as JSON text. A value that cannot be converted to its declared type becomes `NA`, and the reason is recorded in `failure_reason`.

### Experimental Factors

Factors are a named list of vectors. The name becomes the column name; the vector values are the levels:

```r
factors <- list(
  example = c(
    "",
    "Examples of a low rating are grain and dull.",
    "Examples of a high rating are gun and thrill.",
    "Examples of both ends are provided."
  ),
  scale_wording = c("1-9", "0-100")
)
```

This creates 4 x 2 = 8 condition combinations, each crossed with every item, model, and iteration.

## Result Object

`llm_simulation()` returns a `sim_result` object -- a list with two elements:

- **`data`** -- a data frame with one row per LLM call
- **`metadata`** -- call arguments, seeds, session info, and a condition grid

Access columns either as `result$data$rating` or with the shorthand `result$rating`.

Each row describes one LLM call:

| Column | Content |
|---|---|
| `condition_id`, `iteration`, `item_id` | Position in the design (`item_id` indexes `items`) |
| `model`, `system_prompt`, factor columns | The condition; R factors in the order of the design (factors with only numeric levels stay numeric) |
| `temperature` | Temperature set via `ellmer_params` (`NA` if not set) |
| `seed` | Seed sent with the call (`NA` if the provider does not support seeds) |
| `iteration_start_time`, `duration_ms` | Start time and duration of the call |
| `tokens_in`, `tokens_out`, `cost_usd` | Usage as reported by the provider |
| `energy_kwh_share` | Estimated share of the measured energy (see `track_energy`; the measured blocks are in `metadata$energy_blocks`) |
| `number_of_retries`, `failure_reason` | Retries and error message (`NA` on success); also lists answers rejected because of their type, enum or `value_range` |
| `failure_response` | The model's answer as returned, for failed or invalid calls only (including answers outside a `value_range`) |

plus one column per field of the response schema.

### Factor Level Slimming

When factor levels are long text strings, the `max_text_length` parameter replaces them with short IDs (e.g. `example_1`, or the names of the levels) to keep result rows compact; long system prompts are shortened the same way (their names, or `system_prompt_1`, ...). The original text is preserved in `result$metadata$factor_mappings`.

## Analysis

Once you have simulation results, you can compare the LLM ratings with a criterion: a reference value for each item, such as human ratings or known true values. Run `?llmsim` in R for an overview of all functions.

### Joining Criterion Data

```r
# Criterion values for the three Quick Start items (made up for this example)
criterion_data <- data.frame(
  item_text = c("happy day", "dark cloud", "bright smile"),
  gold_rating = c(90, 20, 85)
)

joined <- join_criterion(
  sim_result = results,
  criterion = criterion_data,
  key_col = "item_text",   # column in criterion_data that holds the item text
  add_cols = "gold_rating",
  drop_unmatched = FALSE   # keep all simulation rows
)
```

This appends criterion columns to the simulation data, matched on item text. The examples below use `joined`.

It also works on combined results (e.g. from `combine_simulations()` or `extend_simulation()`): each row is matched using the items vector of its own simulated run, so different runs may use different item sets.

### Computing Correlations

```r
cors <- evaluate_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model", "example"),
  ci_level = 0.95
)
```

For each iteration of each condition, correlates the model's ratings of all items with the criterion (Pearson correlation), then averages these correlations within the `group_by` groups. `correlation` therefore says how well a *single* answer per item agrees with the criterion; to see how agreement grows when several answers per item are averaged, use `boot_correlations()` (below). The output also contains the standard error (`se`) and confidence interval (`ci_lower`, `ci_upper`) of the mean correlation, and the averaged confidence interval of a single iteration's correlation (`avg_ci_lower`, `avg_ci_upper`).

### Computing Error Metrics

```r
errs <- evaluate_errors(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model")
)
```

Returns Mean Absolute Error (MAE) and Root Mean Square Error (RMSE) per group.

### Missingness Report

```r
missingness_report(results, threshold = 0.1)
```

Reports the NA rate for schema-derived columns grouped by model and factor columns, flagging combinations where the NA rate exceeds a threshold. The column `n_out_of_range` counts calls whose answer was rejected by a `value_range` (these are also part of `n_na`).

### Mean Ratings per Group

```r
aggregate_simulation(results, group_by = c("model", "item"))
```

Returns one row per group with the mean rating, its standard error, confidence interval and the number of ratings. Other summaries (e.g. `fun = median`, with `boot = TRUE` for the uncertainty) are possible.

### How Many Iterations Are Needed?

```r
stability <- boot_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  n_iter = c(1, 2, 3)
)
plot_boot_correlations(boot_correlations_result = stability)
```

Simulates studies that asked each model 1, 2, 5, ... times per item, averages the answers per item and correlates the averages with the criterion. The curve usually rises and levels off; where it levels off, more iterations add little. `n_iter` can be at most the number of iterations you ran; without `n_iter`, both functions choose steps up to that number. Passing the table as `boot_correlations_result` plots exactly its numbers; `plot_boot_correlations(joined, ...)` computes them itself. `x_scale = "log2"`, `"log10"` or `"categorical"` changes the spacing of the x axis.

## Plotting

### Distribution Plot

```r
plot_distribution(
  joined,
  llm_col = "rating",
  facet_by = "model",
  geom = "histogram",
  bin_width = 1
)
```

### Correlation Plot

```r
plot_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model"),
  facet_by = c("model")
)
```

Displays mean correlations as points, with their confidence interval as error bars (`ci_lower`, `ci_upper`) and the averaged confidence interval of a single correlation as grey tiles (`avg_ci_lower`, `avg_ci_upper`).

## Reproducibility

### Checkpointing

For long runs, enable checkpointing to resume after interruptions:

```r
results <- llm_simulation(
  design = design,
  iterations = 50,
  response_schema = schema,
  checkpoint_dir = "my_checkpoint/",
  checkpoint_interval = 10,
  cleanup_on_success = TRUE
)
```

Progress is saved every `checkpoint_interval` calls and also when the run stops because of an error or Ctrl-C. Re-running with the same arguments and `checkpoint_dir` resumes where it left off. The checkpoint validates that the call arguments match — if they differ, the run stops with an error rather than silently resume with mismatched parameters. Settings that do not change the calls may differ: `delay`, `max_text_length`, `track_energy`, `strip_items`, `checkpoint_interval`, `cleanup_on_success`, `verbose`, `show_errors`, and credentials. See `?llm_simulation` (argument `checkpoint_dir`) for the full rules.

You can also resume explicitly with `continue_simulation()`, which reads the checkpoint and reconstructs the original `llm_simulation()` call from the stored arguments:

```r
# After the run above was interrupted (error, Ctrl-C, crash):
results <- continue_simulation("my_checkpoint/")

# Credentials are never stored in the checkpoint; if they were passed
# via `...` (rather than environment variables), supply them again instead:
# results <- continue_simulation("my_checkpoint/", api_key = "sk-...")
```

Note that `max_retries`, `backoff_base`, and `backoff_max` are always taken from the checkpoint (they are part of its call-argument hash), so they cannot be overridden through `...`.

### Seeds

Every call gets a seed; all seeds are stored in `results$metadata$seeds`. Call `set.seed()` before `llm_simulation()` to make the generated seeds themselves reproducible, or pass them explicitly via `seeds`. Seeds are only sent to providers that support them (e.g. Ollama, OpenAI-compatible servers, Gemini). OpenAI and Anthropic ignore seeds: their calls are sent without one, their `seed` column is `NA`, and a warning says so. Even with a seed, outputs may differ across hardware, software versions, and model updates, so record model versions (e.g. the Ollama model digest) alongside your results.

### Simulation Archives

Save results as a shareable archive:

```r
archive_simulation(results, path = "my_results.tar.gz")

# Reload later
loaded <- read_simulation_archive("my_results.tar.gz")

# Re-run with the same seeds (does it reproduce?) ...
same <- replicate_simulation(loaded, seeds = "same")
# ... or with new seeds and more iterations (do the conclusions hold?)
reproduced <- replicate_simulation(loaded, iterations = 10)
```

The archive contains the results data, call arguments, seeds, session info, and the prompt template. If the item texts may not be shared, remove them first with `remove_items(results)` (or run with `strip_items = TRUE`).

### Which Function After a Run?

| Situation | Use | Seeds | Result |
|---|---|---|---|
| The run stopped (error, Ctrl-C, crash) | `continue_simulation()` with the checkpoint folder | original | the same run, completed |
| Check whether a finished run reproduces | `replicate_simulation(seeds = "same")` | original | separate new result |
| Check whether conclusions hold with new random draws | `replicate_simulation()` | new | separate new result |
| Add iterations, items, models or conditions | `extend_simulation()` | new | original + new in one result |
| Put existing results into one object | `combine_simulations()` | — | one result |

In combined results the column `simulation_id` tells which run each row comes from.

## Example Workflow

The following example follows the study design of Martínez et al. (2024); the prompt and factor phrasings are taken verbatim. The expressions are an illustrative set of English multi-word expressions.

<!--
@article{martinezUsingLargeLanguage2024,
  title = {Using Large Language Models to Estimate Features of Multi-Word Expressions: {{Concreteness}}, Valence, Arousal},
  author = {Mart{\'i}nez, Gonzalo and Molero, Juan Diego and Gonz{\'a}lez, Sandra and Conde, Javier and Brysbaert, Marc and Reviriego, Pedro},
  year = 2024,
  journal = {Behavior Research Methods},
  volume = {57},
  number = {1},
  pages = {5},
  doi = {10.3758/s13428-024-02515-z}
}
-->

```r
library(llmsim)
library(ellmer)

# --- Multi-word expressions to rate ---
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

# --- Prompt ---
prompt <- paste0(
  "Could you please rate how reading the following multi-word expression makes a person feel. ",
  "Use a scale from 1 to 9, where 1 means very negative, bad and 9 means very positive, good. ",
  "{{example}} ",
  "The expression is: {{item}}. ",
  "Only answer a number from 1 to 9. Please limit your answer to numbers."
)

# --- Experimental factors ---
factors <- list(
  example = c(
    no_example = "",
    lower_anchor = "Examples of words that would get a rating of 1 are grain, dull, and rest.",
    upper_anchor = "Examples of words that would get a rating of 9 are gun, lover, and thrill.",
    both_anchors = "Examples of words that would get a rating of 1 are grain, dull, and rest. Examples of words that would get a rating of 9 are gun, lover, and thrill."
  )
)

# --- Build design ---
design <- create_design(
  prompt = prompt,
  items = items,
  models = c("gemma3:4b", "gemma3:12b", "llama3.1:8b"),
  system_prompt = "",
  factors = factors
)

# --- Run simulation (4,800 calls; use iterations = 2 for a quick try) ---
schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating on a scale of 1 to 9")
)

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
  checkpoint_dir = "checkpoints/getting-started",
  checkpoint_interval = 50,
  cleanup_on_success = TRUE
)

print(results)

# --- Join with criterion data ---
# (Using placeholder values for demonstration; replace with real criterion data)
criterion_data <- data.frame(
  item_text = items,
  gold_rating = c(
    1.5, 3.5, 7.0, 5.0, 4.5, 4.5, 5.0, 1.5, 3.0, 3.0,
    6.5, 5.0, 5.5, 3.0, 5.5, 2.5, 7.0, 6.0, 7.0, 2.5
  )
)

joined <- join_criterion(
  sim_result = results,
  criterion = criterion_data,
  key_col = "item_text",
  add_cols = "gold_rating",
  drop_unmatched = FALSE
)

# --- Compute correlations per model and example condition ---
cors <- evaluate_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model", "example"),
  ci_level = 0.95
)

# --- Compute error metrics per model ---
errs <- evaluate_errors(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model")
)

# --- Plot ---
plot_distribution(
  joined,
  llm_col = "rating",
  facet_by = "model",
  geom = "histogram",
  bin_width = 1
)

plot_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model"),
  ci_level = 0.95
)

# --- Save simulation archive ---
archive_simulation(results, path = "my_results.tar.gz")

# Reload and re-run with new seeds (do the conclusions hold?)
loaded <- read_simulation_archive("my_results.tar.gz")
reproduced <- replicate_simulation(loaded)
```

## Mixing Providers

Models can carry their own provider as a prefix, so one design can compare local and cloud models:

```r
design <- create_design(
  prompt = "Rate {{item}} from 1 to 9.",
  items = items,
  models = c("ollama/llama3.1:8b", "openai/gpt-4.1-nano"),
  system_prompt = ""
)
results <- llm_simulation(design, iterations = 5, response_schema = schema)
```

A single `host_url` applies only to models of the default `provider`; models with another provider prefix use that provider's standard endpoint. To give models different servers, name the URLs by model:

```r
llm_simulation(
  design, iterations = 5, response_schema = schema,
  host_url = c("ollama/llama3.1:8b" = "http://gpu-server:11434")
)
```

The endpoint used for each model is stored in `results$metadata$endpoints`.

## Currently Supported

- Multiple LLM backends via `ellmer` (Ollama, LM Studio, OpenAI-compatible servers, OpenAI, Anthropic, Gemini, OpenRouter, ...), also mixed in one design
- Prompt templates from inline strings or `.md`/`.txt` files
- Arbitrary experimental factors crossed into a condition grid
- Custom response schemas through `ellmer::type_object()`
- Per-call seeds (where the provider supports them), randomized call order, and checkpointing with resume after errors or interrupts
- Retry logic with exponential backoff for transient errors
- simulation archives for sharing and re-running studies
