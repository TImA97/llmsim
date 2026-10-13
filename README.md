# llmsim

Run LLM-based simulation studies. Supply a prompt template with `{{placeholder}}` markers, a set of stimuli items, and a list of experimental factors -- the package crosses all dimensions (models x conditions x items x iterations) and collects structured ratings from any LLM backend via [`ellmer`](https://github.com/grantmcdermott/ellmer).

## Installation

**Requires R >= 4.1.0** (the package uses the native pipe `|>` and function shorthand `\(...\)` syntax introduced in R 4.1).

```r
# From local directory
devtools::load_all("llmsim")

# Or install properly
devtools::install("llmsim")
```

## Quick Start

```r
library(llmsim)
library(ellmer)

design <- create_design(
  prompt = "Rate how this makes a person feel on a 0-100 scale: {{item}}",
  items  = c("happy day", "dark cloud", "bright smile"),
  factors = list(example = c("", "Examples of 100 are vacation and laugh.")),
  models = c("llama3.1", "gemma3:12b"),
  system_prompt = "You are a helpful assistant."
)

llm_simulation(
  design = design,
  iterations = 3,
  provider = "ollama",
  response_schema = ellmer::type_object(
    rating = ellmer::type_integer("Rating")
  )
)
```

For cloud providers (OpenAI, Anthropic), authenticate via environment variables:

```r
Sys.setenv(OPENAI_API_KEY = "sk-...")  # or set in .Renviron
```

Do not pass `api_key` directly when mixing providers in a single run — all extra arguments are forwarded to every LLM call. Environment variables are the proper approach.

## How It Works

`llm_simulation()` builds a full factorial design from the inputs you give it:

- **Items** -- the stimuli (words, phrases, sentences, etc.) to rate
- **Factors** -- a named list where each element is a vector of level values. Each list element becomes a factor column crossed with all others
- **Models** -- one or more model names (as recognized by your LLM backend)
- **Iterations** -- independent repetitions of the full design via `iterations`

Every combination is called once per iteration. For example, 9 items x 4 factor levels x 2 models x 5 iterations = 360 LLM calls.

### Prompt Templates

The `prompt` argument accepts a string with `{{placeholder}}` markers. Two placeholders are reserved:

| Placeholder | Description |
|---|---|
| `{{item}}` | The current stimulus item (auto-filled) |
| `{{...}}` | Any other placeholder must match a factor name in `factors` |

You can also load a prompt from a `.md` or `.txt` file by passing the file path as `prompt`.

### Response Schemas

By default the package expects a free-text response. For structured output (recommended), pass an `ellmer` type object via `response_schema`:

```r
response_schema = ellmer::type_object(
  rating = ellmer::type_integer("Rating"),
  confidence = ellmer::type_integer("Confidence 1-5")
)
```

Each named field becomes a column in the result data frame.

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

Each row includes metadata columns (`iteration`, `item_id`, `model`, `condition_id`, `duration_ms`, `tokens_in`, `tokens_out`, `cost_usd`, `failure_reason`, `seed`) plus any schema-derived columns from your response.

### Factor Level Slimming

When factor levels are long text strings, the `max_text_length` parameter replaces them with short IDs (e.g. `example_1`) to keep result rows compact. The original text is preserved in `result$metadata$factor_mappings`.

## Analysis

Once you have simulation results, you can compare LLM ratings against criterion data.

### Joining Criterion Data

```r
combined <- join_criterion(
  sim_result = results,
  criterion = criterion_df,
  key_col = "item",      # column in criterion that matches item text
  drop_unmatched = FALSE # keep all simulation rows
)
```

This appends criterion columns to the simulation data, matched on item text.

It also works on combined results (e.g. from `combine_simulations()` or `extend_simulation()`): each row is matched using the items vector of its own simulated run, so different runs may use different item sets.

### Computing Correlations

```r
cors <- compute_correlations(
  combined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model", "example"),
  ci_level = 0.95
)
```

Computes Pearson correlations per item-group, then aggregates by the columns in `group_by`, including confidence intervals and MCSE bounds on the mean correlation.

### Computing Error Metrics

```r
errs <- compute_errors(
  combined,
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

Reports the NA rate for schema-derived columns grouped by model and factor columns, flagging combinations where the NA rate exceeds a threshold.

## Plotting

### Distribution Plot

```r
plot_distribution(
  combined,
  value_col = "rating",
  facet_by = "model",
  geom = "histogram",
  bin_width = 1
)
```

### Correlation Plot

```r
plot_correlations(
  combined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model"),
  facet_by = c("model")
)
```

Displays mean correlations as points with MCSE error bars and grey tiles showing averaged per-correlation confidence bounds.

## Reproducibility

### Checkpointing

For long runs, enable checkpointing to resume after interruptions:

```r
results <- llm_simulation(
  design = design,
  iterations = 50,
  checkpoint_dir = "my_checkpoint/",
  checkpoint_interval = 10,
  cleanup_on_success = TRUE
)
```

If the run is interrupted, re-running with the same `checkpoint_dir` will resume where it left off. The checkpoint validates that call arguments match — if they differ, the run will stop with an error rather than silently resume with mismatched parameters.

You can also resume explicitly with `continue_simulation()`, which reads the checkpoint and reconstructs the original `llm_simulation()` call from the stored arguments:

```r
results <- continue_simulation("my_checkpoint/")

# Provider options that are not stored in the checkpoint (e.g. API keys)
# must be re-supplied via `...`:
results <- continue_simulation("my_checkpoint/", api_key = "sk-...")
```

Note that `max_retries`, `backoff_base`, and `backoff_max` are always taken from the checkpoint (they are part of its call-argument hash), so they cannot be overridden through `...`.

### Reproducibility Packs

Bundle results into a shareable archive:

```r
repro_pack(results, path = "my_results.tar.gz")

# Reload later
loaded <- read_repro_pack("my_results.tar.gz")

# Re-run with different iteration count
reproduced <- replicate_simulation(loaded, iterations = 10)
```

The archive contains the results data, call arguments, seeds, session info, and the prompt template.

## Example Workflow

The following example replicates a study design from Martínez et al. (2024). Expressions and factor phrasings are taken verbatim.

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

# --- Expressions from Martínez et al. (2024) ---
expressions <- c(
  "hit rock bottom",
  "drug addict",
  "death penalty",
  "jail cell",
  "more the merrier",
  "chocolate syrup",
  "gift card",
  "ice cream cone",
  "starry sky"
)

# --- Prompt ---
prompt <- paste0(c(
  "Could you please rate how reading the following multi-word expression makes a person feel.",
  "Use a scale from 1 to 9, where 1 means very negative, bad and 9 means very positive, good.",
  "{{example}}",
  "The expression is: {{item}}.",
  "Only answer a number from 1 to 9. Please limit your answer to numbers."
), collapse = " ")

# --- Experimental factors ---
factors <- list(
  example = c(
    "",
    "Examples of words that would get a rating of 1 are grain, dull, and rest.",
    "Examples of words that would get a rating of 9 are gun, lover, and thrill.",
    "Examples of words that would get a rating of 1 are grain, dull, and rest. Examples of words that would get a rating of 9 are gun, lover, and thrill."
  )
)

# --- Build design ---
design <- create_design(
  prompt = prompt,
  items = expressions,
  factors = factors,
  models = c("gemma3:4b", "llama3.1:8b"),
  system_prompt = ""
)

# --- Run simulation ---
results <- llm_simulation(
  design = design,
  iterations = 5,
  response_schema = ellmer::type_object(
    rating = ellmer::type_integer("Rating")
  ),
  max_text_length = 20,
  cleanup_on_success = TRUE,
  checkpoint_interval = 10
)

print(results)

# --- Join with criterion data ---
# (Using placeholder values for demonstration; replace with real criterion data)
criterion <- data.frame(
  item = expressions,
  gold_rating = c(1.5, 2.0, 2.5, 3.0, 6.5, 7.0, 7.5, 8.0, 8.5)
)

combined <- join_criterion(
  sim_result = results,
  criterion = criterion,
  key_col = "item",
  drop_unmatched = FALSE
)

# --- Compute correlations per model and example condition ---
cors <- compute_correlations(
  combined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model", "example"),
  ci_level = 0.95
)

# --- Compute error metrics per model ---
errs <- compute_errors(
  combined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model")
)

# --- Plot ---
plot_distribution(
  combined,
  value_col = "rating",
  facet_by = "model",
  geom = "histogram",
  bin_width = 1
)

plot_correlations(
  combined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model"),
  ci_level = 0.95
)

# --- Save reproducibility pack ---
repro_pack(results, path = "my_results.tar.gz")

# Reload and re-run with different iteration count
loaded <- read_repro_pack("my_results.tar.gz")
reproduced <- replicate_simulation(loaded, iterations = 10)
```

## Currently Supported

- Multiple LLM backends via `ellmer` (Ollama, OpenAI, Anthropic, LM Studio)
- Prompt templates from inline strings or `.md`/`.txt` files
- Arbitrary experimental factors crossed into a condition grid
- Custom response schemas through `ellmer::type_object()`
- Per-call seed tracking and checkpointing for reproducibility
- Retry logic with exponential backoff for transient errors
- Reproducibility packs for sharing and re-running studies
