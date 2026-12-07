# Getting Started with llmsim

The `llmsim` package runs LLM-based simulation studies. An LLM
simulation lets you investigate how different methodological factors,
such as the employed rating scale, impact the quality of the obtained
ratings. When using the package, you provide a prompt template, a set of
stimuli items, and experimental factors; the `llmsim` package expands
everything into a full condition grid and calls an LLM backend to
collect structured ratings. This lets you run large-scale experiments
reproducibly, and with full control over the prompt and conditions.
`llmsim` orchestrates the entire workflow — from expanding your
experimental design to calling the LLM, collecting results, and
analyzing the output.

This vignette walks through the complete workflow: creating a design,
running a simulation, exploring results, joining criterion data,
computing correlations and errors, generating plots, and bundling
results for reproducibility.

## Prerequisites

The examples below use **Ollama** as the LLM backend with locally-hosted
models. Make sure:

- Ollama is running (`ollama serve`)
- The models you reference are pulled (`ollama pull gemma3:4b`,
  `ollama pull gemma3:12b`, `ollama pull llama3.1:8b`)

In
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
you choose the backend with `provider = "ollama"` and its address with
`host_url = "http://localhost:11434"` (the default for Ollama). The
`provider = "ollama"` argument tells `llmsim` to use
[`ellmer::chat_ollama()`](https://ellmer.tidyverse.org/reference/chat_ollama.html).
Other providers (`"openai"`, `"anthropic"`, `"lmstudio"`) work the same
way — just change the `provider` value (see “Setting API Keys” at the
end).

## Load Libraries

``` r

library(llmsim)
library(ellmer)
```

## Define Stimuli and Prompt

We will use a set of multi-word expressions as stimuli (the prompt and
factor design below follow Martínez et al., 2024):

``` r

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
```

The prompt template uses `{{placeholder}}` syntax. The `{{item}}`
placeholder is reserved and automatically filled from the stimuli
vector. Any other placeholder must be defined in the `factors` argument
of
[`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md):

``` r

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
```

In this example, `{{example}}` is an experimental factor that tests
whether providing rating examples affects the model’s output.

## Build the Design

A `sim_design` object describes *what* to run. It wraps the prompt,
items, models, system prompts, and factors into one object.

**What are factors?** Factors are experimental conditions — variables
you want to test in your study. Each factor is a named list element
where the name becomes a column in your results, and the values are the
levels you want to compare. For example, you might manipulate the type
of examples shown to the LLM, the system prompt style, or the
instruction format. All factor levels are crossed with all items and
models to create a full factorial design. Naming each element of an
experimental factor allows you to easily identify each condition in the
results.

``` r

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

print(design)
#> sim_design object
#>   Number of conditions: 240
#>   Models              : gemma3:4b, gemma3:12b, llama3.1:8b
#>   Items               : 20
#>   System Prompts      : 1
#>   Factors:
#>     example: 4 levels: no_example, lower_anchor, upper_anchor, both_anchors
```

The design expands to all combinations of models, system prompts, items,
and factor levels. To read the prompts exactly as the models will
receive them, use
[`show_prompts()`](https://tima97.github.io/llmsim/reference/show_prompts.md).
It returns one filled prompt per condition (here 240), so look at a few
of them:

``` r

head(show_prompts(design), 2)
#> [1] "Could you please rate how reading the following multi-word expression makes a person feel. Use a scale from 1 to 9, where 1 means very negative, bad and 9 means very positive, good. The expression is: hit rock bottom. Only answer a number from 1 to 9. Please limit your answer to numbers."
#> [2] "Could you please rate how reading the following multi-word expression makes a person feel. Use a scale from 1 to 9, where 1 means very negative, bad and 9 means very positive, good. The expression is: bite the bullet. Only answer a number from 1 to 9. Please limit your answer to numbers."
```

### Exporting the Design

The condition grid stores `item_id` as an integer index to keep objects
compact. To get the full design with actual item text and resolved
prompts, use
[`expand_design()`](https://tima97.github.io/llmsim/reference/expand_design.md):

``` r

expanded <- expand_design(design)
head(expanded[, c("condition_id", "item_text", "model")])
#>   condition_id                  item_text     model
#> 1            1            hit rock bottom gemma3:4b
#> 2            2            bite the bullet gemma3:4b
#> 3            3              break the ice gemma3:4b
#> 4            4            spill the beans gemma3:4b
#> 5            5 let the cat out of the bag gemma3:4b
#> 6            6               on the fence gemma3:4b

# The complete prompt of the first condition
expanded$filled_prompt[1]
#> [1] "Could you please rate how reading the following multi-word expression makes a person feel. Use a scale from 1 to 9, where 1 means very negative, bad and 9 means very positive, good. The expression is: hit rock bottom. Only answer a number from 1 to 9. Please limit your answer to numbers."
```

This returns a data frame with `item_text` and `filled_prompt` columns —
useful for reviewing exactly what each condition will look like before
running the simulation.

The `example` column holds the full example sentences, which makes the
table hard to read. With `labels = TRUE`, long texts are shown by their
labels, exactly as they will appear in the result (here the names
`no_example`, `lower_anchor`, …):

``` r

head(expand_design(design, labels = TRUE, include_prompts = FALSE))
#>   condition_id item_id system_prompt    example     model                  item_text
#> 1            1       1               no_example gemma3:4b            hit rock bottom
#> 2            2       2               no_example gemma3:4b            bite the bullet
#> 3            3       3               no_example gemma3:4b              break the ice
#> 4            4       4               no_example gemma3:4b            spill the beans
#> 5            5       5               no_example gemma3:4b let the cat out of the bag
#> 6            6       6               no_example gemma3:4b               on the fence
```

Write the table to disk with
[`write_design_csv()`](https://tima97.github.io/llmsim/reference/write_design_csv.md)
(which also accepts `labels = TRUE`):

``` r

write_design_csv(design, path = "my_design.csv")
```

## Run the Simulation

The
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
function accepts the design and controls *how* the run is executed. A
`response_schema` tells the LLM which structure to return:

``` r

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
  checkpoint = checkpoint_options(dir = "checkpoints/getting-started")
)
```

**Following along without a model.** The result of exactly this run
ships with the package as `example_sim`, so you can run the rest of this
vignette without Ollama. All output below comes from it:

``` r

results <- example_sim
```

The `iterations` argument controls how many times each condition is
repeated. During the run, a progress bar per model shows the share of
completed calls and the estimated time remaining. With 240 conditions
(20 items × 4 levels of `example` × 3 models) and 20 iterations, this
run makes 4,800 calls, which can take an hour or more depending on your
hardware. For a quick try, use `iterations = 2`.

Key arguments: - **`provider`** — The LLM backend (`"ollama"`,
`"openai"`, `"anthropic"`, etc.) - **`host_url`** — The server URL
(default for Ollama is `http://localhost:11434`) - **`response_schema`**
— An
[`ellmer::type_object()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
that defines the structure the LLM should return. Schema fields become
columns in your results - **`value_range`** — The valid range of numeric
answers, here 1 to 9 (both included). A rating outside it, e.g. `12`,
becomes `NA`, and `failure_reason` records what the model answered. The
check does not tell the model about the range, so the prompt and the
field description state it as well - **`ellmer_params`** — Parameters
passed to the LLM backend, e.g. `temperature` (globally or per model).
See the advanced-features vignette - **`call_order`** — Order of the
calls. `"random_within_model"` shuffles the calls of each model, so that
changes during the run (e.g. server load) do not line up with particular
conditions. Use `"random"` for cloud APIs, where switching models is
free - **`checkpoint`** — Settings for saving partial results, created
with
[`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md).
`dir` is the folder for the checkpoint file; if the run is interrupted,
you can resume from where it left off. Use a stable folder, not
[`tempfile()`](https://rdrr.io/r/base/tempfile.html), so the checkpoint
survives a crashed R session. `interval` sets how often (in calls) a
checkpoint is saved (default: 50), `cleanup` whether the checkpoint file
is deleted after a successful run (default: `TRUE`) -
**`max_text_length`** — Maximum character length for factor level text
in results. Longer text is replaced with short IDs (e.g. `example_1`) to
keep results and checkpoints compact. Set to `NULL` (or `0`) to disable

Checkpointing saves partial results to disk every `interval` calls, and
also when the run stops because of an error or because you pressed
Ctrl-C / Esc. Resume with
`continue_simulation("checkpoints/getting-started")`, or by running the
same
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
call again. The checkpoint file is deleted automatically on success
unless you set `checkpoint_options(..., cleanup = FALSE)`.

## Explore Results

The result is a `sim_result` S3 object with a `data` element (one row
per LLM call) and a `metadata` element (call info, seeds, timing):

``` r

print(results)
#> sim_result object
#>   Number of conditions : 240
#>   Rows                 : 4800
#>   Columns              : 18
#>   Models               : gemma3:4b, gemma3:12b, llama3.1:8b
#>   Items                : 20
#>   Factors:
#>     example: 4 levels: no_example, lower_anchor, upper_anchor, both_anchors
#>   Iterations           : 20
#>   Total failed calls   : 3 of 4800 (0.1%); see failure_reason, failure_response
#>     outside value_range: 3 of these 3
#>   Duration             : 1699.9 seconds
#>   Energy               : 0.0922 kWh
summary(results)
#> Summary of simulation
#> ---------------------
#>   Package   : llmsim 0.1.0; ellmer 0.5.0
#>   R         : R version 4.6.2 (2026-10-29)
#>   Server    : ollama 0.40.16: all 3 models
#>   Run       : 2026-12-02 09:58:26 to 2026-12-02 10:26:45
#>   Duration  : 1699.9 seconds
#>   Energy    : 0.0922 kWh
#>   Items     : 20
#>   Iterations: 20
#>   Models    : gemma3:4b, gemma3:12b, llama3.1:8b
#>   Factors:
#>     example: 4 levels: no_example, lower_anchor, upper_anchor, both_anchors
#> 
#> Missingness report:
#>        model      example   n n_na n_out_of_range na_rate flagged
#>  llama3.1:8b   no_example 400    1              1   0.002   FALSE
#>  llama3.1:8b lower_anchor 400    1              1   0.002   FALSE
#>  llama3.1:8b both_anchors 400    1              1   0.002   FALSE
#>    gemma3:4b   no_example 400    0              0   0.000   FALSE
#>    gemma3:4b lower_anchor 400    0              0   0.000   FALSE
#>    gemma3:4b upper_anchor 400    0              0   0.000   FALSE
#>    gemma3:4b both_anchors 400    0              0   0.000   FALSE
#>   gemma3:12b   no_example 400    0              0   0.000   FALSE
#>   gemma3:12b lower_anchor 400    0              0   0.000   FALSE
#>   gemma3:12b upper_anchor 400    0              0   0.000   FALSE
#>   gemma3:12b both_anchors 400    0              0   0.000   FALSE
#>  llama3.1:8b upper_anchor 400    0              0   0.000   FALSE
#> 
#> Values outside value_range: 3 of 4800 calls (0.1%)
#> 
#> Summary statistics (across all items):
#>   column      mean  med   sd   se       95% CI 
#>   rating      5.02 5.00 2.02 0.03 [4.96, 5.07] 
#> 
#> Per-factor breakdowns:
#> 
#>   Factor: model (3 levels)
#>     column      level        mean  med   sd   se       95% CI 
#>     rating      gemma3:4b    4.59 4.00 2.09 0.05 [4.49, 4.69] 
#>     rating      gemma3:12b   4.85 5.00 1.96 0.05 [4.75, 4.95] 
#>     rating      llama3.1:8b  5.61 6.00 1.88 0.05 [5.52, 5.70] 
#> 
#> 
#>   Factor: example (4 levels)
#>     column      level         mean  med   sd   se       95% CI 
#>     rating      no_example    5.21 6.00 2.04 0.06 [5.10, 5.33] 
#>     rating      lower_anchor  5.19 6.00 2.06 0.06 [5.07, 5.30] 
#>     rating      upper_anchor  4.76 5.00 1.97 0.06 [4.65, 4.87] 
#>     rating      both_anchors  4.90 5.00 2.00 0.06 [4.79, 5.02] 
#> 
#> 
#> Slimmed factors (text that was abbreviated to shorter labels):
#>   example              4 levels
head(results$data[, c("model", "example", "item_id", "iteration", "rating")])
#>       model    example item_id iteration rating
#> 1 gemma3:4b no_example       1         1      2
#> 2 gemma3:4b no_example       1         2      2
#> 3 gemma3:4b no_example       1         3      2
#> 4 gemma3:4b no_example       1         4      2
#> 5 gemma3:4b no_example       1         5      2
#> 6 gemma3:4b no_example       1         6      2
```

The [`summary()`](https://rdrr.io/r/base/summary.html) method shows
missingness, simulation conditions, overall statistics (mean, median,
SD, SE, 95% CI), and per-factor breakdowns for all manipulated factors
including model and system prompt.

Access columns with the `$` operator: `results$data$rating`,
`results$data$model`.

### Checking for Failed Calls

A call that fails (for example because a model name is misspelled, the
server is not reachable, or the model’s answer does not match the
schema) does not stop the run. Its row is kept, with `NA` in the
response columns and the error message in `failure_reason`.
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
warns at the end of a run with failures, and `print(results)` reports
the number of failed calls. Always check them before analyzing:

``` r

table(results$data$failure_reason, useNA = "ifany")
#> 
#> Field 'rating': -5 is outside the value range 1 to 9 
#>                                                    1 
#> Field 'rating': -8 is outside the value range 1 to 9 
#>                                                    1 
#> Field 'rating': -9 is outside the value range 1 to 9 
#>                                                    1 
#>                                                 <NA> 
#>                                                 4797

# What did the model actually answer when its response could not be used?
failed <- results$data[!is.na(results$data$failure_reason), ]
head(failed[, c("model", "failure_reason", "failure_response")])
#>            model                                       failure_reason
#> 3455 llama3.1:8b Field 'rating': -9 is outside the value range 1 to 9
#> 3680 llama3.1:8b Field 'rating': -8 is outside the value range 1 to 9
#> 4632 llama3.1:8b Field 'rating': -5 is outside the value range 1 to 9
#>                             failure_response
#> 3455            {\n\n"rating"\n\n   :-9\n\n}
#> 3680 {\n\n   \t                "rating" :-8}
#> 4632                  {\n\n"rating" :-5\n\n}
```

In the example run, no call failed for technical reasons, but
`llama3.1:8b` answered three times with a negative number (e.g. `-9`).
`value_range` rejected these answers: their `rating` is `NA`,
`failure_reason` gives the value, and `failure_response` shows the
model’s answer as it arrived.

To see failures while the run is going, set `show_errors = TRUE`. A
short pilot run (a few items, `iterations = 1`) is the quickest way to
catch such problems before starting the full simulation.

### Cost Summary

The
[`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md)
function provides a per-model breakdown of token usage, costs, and
durations, along with an extrapolation table that projects costs for
larger runs. Local models have no cost, so `cost_usd` is `NA` for them;
token counts are shown when the server reports them, and durations are
always available since they are measured by `llmsim`.

``` r

cost_summary(results)
#> Cost summary
#>   group                 n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b               1,600            0     16,048      14,400          NA         NA     0.0214kWh     399.0s      0.2s
#>   gemma3:12b              1,600            0     16,048      26,639          NA         NA     0.0478kWh     632.8s      0.4s
#>   llama3.1:8b             1,600            0      3,848      15,330          NA         NA     0.0229kWh     386.9s      0.2s
#>   Total                   4,800            0     35,944      56,369          NA         NA     0.0922kWh    1418.7s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Extrapolated costs (Total x factor)
#>   factor                n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   2x                      9,600            0     71,888     112,738          NA         NA     0.1843kWh    2837.4s      0.3s
#>   5x                     24,000            0    179,720     281,845          NA         NA     0.4608kWh    7093.4s      0.3s
#>   10x                    48,000            0    359,440     563,690          NA         NA     0.9216kWh   14186.9s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1699.9 seconds
cost_summary(results, group_by = c("model", "example"))
#> Cost summary
#>   group                       n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b / no_example          400            0      3,632       3,600          NA         NA     0.0054kWh     103.6s      0.3s
#>   gemma3:4b / lower_anchor        400            0      4,012       3,600          NA         NA     0.0052kWh      97.4s      0.2s
#>   gemma3:4b / upper_anchor        400            0      4,012       3,600          NA         NA     0.0053kWh      98.2s      0.2s
#>   gemma3:4b / both_anchors        400            0      4,392       3,600          NA         NA     0.0055kWh      99.7s      0.2s
#>   gemma3:12b / no_example         400            0      3,632       6,657          NA         NA     0.0127kWh     174.2s      0.4s
#>   gemma3:12b / lower_anchor       400            0      4,012       6,880          NA         NA     0.0120kWh     157.1s      0.4s
#>   gemma3:12b / upper_anchor       400            0      4,012       6,202          NA         NA     0.0112kWh     146.6s      0.4s
#>   gemma3:12b / both_anchors       400            0      4,392       6,900          NA         NA     0.0119kWh     155.0s      0.4s
#>   llama3.1:8b / no_example        400            0        984       3,708          NA         NA     0.0058kWh      99.5s      0.2s
#>   llama3.1:8b / lower_anchor      400            0        955       3,801          NA         NA     0.0057kWh      95.8s      0.2s
#>   llama3.1:8b / upper_anchor      400            0        945       3,974          NA         NA     0.0057kWh      96.4s      0.2s
#>   llama3.1:8b / both_anchors      400            0        964       3,847          NA         NA     0.0056kWh      95.3s      0.2s
#>   Total                         4,800            0     35,944      56,369          NA         NA     0.0922kWh    1418.7s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------------
#> 
#> Extrapolated costs (Total x factor)
#>   factor                n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   2x                      9,600            0     71,888     112,738          NA         NA     0.1843kWh    2837.4s      0.3s
#>   5x                     24,000            0    179,720     281,845          NA         NA     0.4608kWh    7093.4s      0.3s
#>   10x                    48,000            0    359,440     563,690          NA         NA     0.9216kWh   14186.9s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1699.9 seconds
cost_summary(results, extrapolate = c(3, 10, 20))
#> Cost summary
#>   group                 n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b               1,600            0     16,048      14,400          NA         NA     0.0214kWh     399.0s      0.2s
#>   gemma3:12b              1,600            0     16,048      26,639          NA         NA     0.0478kWh     632.8s      0.4s
#>   llama3.1:8b             1,600            0      3,848      15,330          NA         NA     0.0229kWh     386.9s      0.2s
#>   Total                   4,800            0     35,944      56,369          NA         NA     0.0922kWh    1418.7s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Extrapolated costs (Total x factor)
#>   factor                n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   3x                     14,400            0    107,832     169,107          NA         NA     0.2765kWh    4256.1s      0.3s
#>   10x                    48,000            0    359,440     563,690          NA         NA     0.9216kWh   14186.9s      0.3s
#>   20x                    96,000            0    718,880   1,127,380          NA         NA     1.8432kWh   28373.7s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1699.9 seconds
```

## Aggregate Results

This answers the question: *what do the LLM ratings look like when
grouped by item, model, or condition?* The
[`aggregate_simulation()`](https://tima97.github.io/llmsim/reference/aggregate_simulation.md)
function computes a per-group summary statistic for every numeric schema
column — the mean by default — together with its standard error,
confidence interval, and the count of non-missing observations.

``` r

# Per-item mean with SE and 95% CI
aggregate_simulation(results, group_by = "item")
#> aggregate_simulation(): confidence intervals are kept within the value range of the run (rating: 1 to 9). Set ci_lower_bound and ci_upper_bound to other numbers, or to NULL for no limit.
#>    item_id rating_n rating_agg  rating_se rating_ci_lower rating_ci_upper
#> 1        1      240   2.070833 0.07009107        1.932758        2.208909
#> 2        2      240   4.062500 0.10480627        3.856038        4.268962
#> 3        3      240   6.700000 0.04581510        6.609747        6.790253
#> 4        4      239   5.523013 0.09502437        5.335816        5.710209
#> 5        5      240   5.625000 0.07401727        5.479190        5.770810
#> 6        6      240   4.133333 0.06571850        4.003872        4.262795
#> 7        7      240   6.800000 0.04306914        6.715156        6.884844
#> 8        8      240   2.450000 0.10491745        2.243319        2.656681
#> 9        9      240   3.604167 0.06903850        3.468165        3.740168
#> 10      10      240   2.870833 0.06508709        2.742616        2.999051
#> 11      11      240   6.770833 0.05761349        6.657338        6.884328
#> 12      12      239   5.322176 0.06968166        5.184904        5.459447
#> 13      13      239   5.343096 0.06759077        5.209944        5.476249
#> 14      14      240   3.329167 0.06999151        3.191288        3.467046
#> 15      15      240   6.520833 0.04758752        6.427089        6.614578
#> 16      16      240   3.154167 0.07530688        3.005817        3.302517
#> 17      17      240   7.225000 0.02764905        7.170533        7.279467
#> 18      18      240   6.941667 0.04030552        6.862267        7.021066
#> 19      19      240   7.858333 0.02743807        7.804282        7.912385
#> 20      20      240   4.004167 0.07267981        3.860992        4.147341

# Group by model and the example factor
aggregate_simulation(results, group_by = c("model", "example"))
#> aggregate_simulation(): confidence intervals are kept within the value range of the run (rating: 1 to 9). Set ci_lower_bound and ci_upper_bound to other numbers, or to NULL for no limit.
#>          model      example rating_n rating_agg  rating_se rating_ci_lower rating_ci_upper
#> 1    gemma3:4b   no_example      400   4.690000 0.10817349        4.477339        4.902661
#> 2    gemma3:4b lower_anchor      400   4.922500 0.10998398        4.706279        5.138721
#> 3    gemma3:4b upper_anchor      400   4.262500 0.09516631        4.075410        4.449590
#> 4    gemma3:4b both_anchors      400   4.480000 0.10161108        4.280240        4.679760
#> 5   gemma3:12b   no_example      400   5.157500 0.09652734        4.967734        5.347266
#> 6   gemma3:12b lower_anchor      400   5.022500 0.10071167        4.824508        5.220492
#> 7   gemma3:12b upper_anchor      400   4.547500 0.09442802        4.361861        4.733139
#> 8   gemma3:12b both_anchors      400   4.670000 0.09753992        4.478244        4.861756
#> 9  llama3.1:8b   no_example      399   5.786967 0.09284460        5.604440        5.969495
#> 10 llama3.1:8b lower_anchor      399   5.614035 0.09404644        5.429145        5.798925
#> 11 llama3.1:8b upper_anchor      400   5.467500 0.09602297        5.278726        5.656274
#> 12 llama3.1:8b both_anchors      399   5.566416 0.09206465        5.385422        5.747410

# The median, with SE and CI from the bootstrap
aggregate_simulation(results, group_by = "item", fun = median, boot = TRUE)
#> aggregate_simulation(): confidence intervals are kept within the value range of the run (rating: 1 to 9). Set ci_lower_bound and ci_upper_bound to other numbers, or to NULL for no limit.
#>    item_id rating_n rating_agg  rating_se rating_ci_lower rating_ci_upper
#> 1        1      240          2 0.00000000               2               2
#> 2        2      240          3 0.00000000               3               3
#> 3        3      240          7 0.00000000               7               7
#> 4        4      239          6 0.00000000               6               6
#> 5        5      240          6 0.00000000               6               6
#> 6        6      240          4 0.03869751               4               4
#> 7        7      240          7 0.00000000               7               7
#> 8        8      240          2 0.00000000               2               2
#> 9        9      240          4 0.34931078               3               4
#> 10      10      240          3 0.16470315               2               3
#> 11      11      240          7 0.00000000               7               7
#> 12      12      239          6 0.48538088               5               6
#> 13      13      239          5 0.48993779               5               6
#> 14      14      240          3 0.00000000               3               3
#> 15      15      240          6 0.06692891               6               6
#> 16      16      240          3 0.00000000               3               3
#> 17      17      240          7 0.00000000               7               7
#> 18      18      240          7 0.00000000               7               7
#> 19      19      240          8 0.00000000               8               8
#> 20      20      240          4 0.00000000               4               4

# CI without limits
aggregate_simulation(results, group_by = "item", ci_lower_bound = NULL,
                     ci_upper_bound = NULL)
#>    item_id rating_n rating_agg  rating_se rating_ci_lower rating_ci_upper
#> 1        1      240   2.070833 0.07009107        1.932758        2.208909
#> 2        2      240   4.062500 0.10480627        3.856038        4.268962
#> 3        3      240   6.700000 0.04581510        6.609747        6.790253
#> 4        4      239   5.523013 0.09502437        5.335816        5.710209
#> 5        5      240   5.625000 0.07401727        5.479190        5.770810
#> 6        6      240   4.133333 0.06571850        4.003872        4.262795
#> 7        7      240   6.800000 0.04306914        6.715156        6.884844
#> 8        8      240   2.450000 0.10491745        2.243319        2.656681
#> 9        9      240   3.604167 0.06903850        3.468165        3.740168
#> 10      10      240   2.870833 0.06508709        2.742616        2.999051
#> 11      11      240   6.770833 0.05761349        6.657338        6.884328
#> 12      12      239   5.322176 0.06968166        5.184904        5.459447
#> 13      13      239   5.343096 0.06759077        5.209944        5.476249
#> 14      14      240   3.329167 0.06999151        3.191288        3.467046
#> 15      15      240   6.520833 0.04758752        6.427089        6.614578
#> 16      16      240   3.154167 0.07530688        3.005817        3.302517
#> 17      17      240   7.225000 0.02764905        7.170533        7.279467
#> 18      18      240   6.941667 0.04030552        6.862267        7.021066
#> 19      19      240   7.858333 0.02743807        7.804282        7.912385
#> 20      20      240   4.004167 0.07267981        3.860992        4.147341
```

For a scalar statistic this returns one row per group with `rating_agg`,
`rating_se`, `rating_ci_lower`, `rating_ci_upper`, and `rating_n`.
`group_by = "item"` groups by item, pooling the ratings of all models
and levels of `example`: `"item"` stands for the column `item_id`, which
holds the position of the item in `items`. Without `group_by`, each item
gets one row per model and level of `example` (the default of all
analysis functions: the model and every setting that was varied). `fun`
sets the summary (default `mean`), e.g. `median`. With
**`boot = TRUE`**, the SE and CI come from the percentile bootstrap;
`repetitions` sets the number of bootstrap draws (default 1000). The CI
of a mean or median is kept within the `value_range` of the run (here 1
to 9), and a message says so. **`ci_lower_bound`** and
**`ci_upper_bound`** set other limits (numbers) or none (`NULL`).

## Join Criterion Data

To compare LLM ratings with a criterion, i.e. reference values for each
item such as human ratings or known true values, use
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md).
The join is performed on item text:

``` r

criterion_data <- data.frame(
  item_text = items,
  gold_rating = c(
    1.5, 3.5, 7.0, 5.0, 4.5, 4.5, 5.0, 1.5, 3.0, 3.0,
    6.5, 5.0, 5.5, 3.0, 5.5, 2.5, 7.0, 6.0, 7.0, 2.5
  ),
  stringsAsFactors = FALSE
)

joined <- join_criterion(
  sim_result = results,
  criterion = criterion_data,
  key_col = "item_text",
  add_cols = "gold_rating",
  drop_unmatched = FALSE
)
```

The criterion values here are made up for this example; the same values
ship with the package as `example_criterion`. The `key_col` specifies
which column of the criterion data matches the item text. Use `add_cols`
to select only the columns you need. Setting `drop_unmatched = FALSE`
keeps all simulation rows even if some items lack criterion values.

If your criterion data identifies the items by their position in `items`
rather than by their text, join with `by = "item_id"`. This also works
when the item texts were removed from the result (see
[`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md)):

``` r

criterion_by_position <- data.frame(
  item_id = seq_along(items),
  gold_rating = criterion_data$gold_rating
)
joined_by_id <- join_criterion(results, criterion_by_position,
                               key_col = "item_id", by = "item_id")
```

## Compute Correlations

Function
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)
computes Pearson correlations between LLM and criterion ratings, grouped
by experimental factors:

``` r

correlations <- evaluate_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model", "example"),
  ci_level = 0.95
)

correlations
#>          model      example correlation           se  ci_lower  ci_upper avg_ci_lower avg_ci_upper
#> 1    gemma3:4b   no_example   0.8945528 0.0016910254 0.8910134 0.8980921    0.7483088    0.9578792
#> 2    gemma3:4b lower_anchor   0.9233871 0.0009935638 0.9213075 0.9254666    0.8131553    0.9696770
#> 3    gemma3:4b upper_anchor   0.8573551 0.0073669954 0.8419358 0.8727744    0.6699559    0.9422099
#> 4    gemma3:4b both_anchors   0.8860846 0.0037249813 0.8782881 0.8938811    0.7300927    0.9543470
#> 5   gemma3:12b   no_example   0.8528291 0.0044795756 0.8434532 0.8622049    0.6595742    0.9403826
#> 6   gemma3:12b lower_anchor   0.9223769 0.0046328229 0.9126803 0.9320735    0.8114910    0.9692176
#> 7   gemma3:12b upper_anchor   0.9045288 0.0026092239 0.8990676 0.9099900    0.7705763    0.9619740
#> 8   gemma3:12b both_anchors   0.9141466 0.0028238360 0.9082362 0.9200570    0.7922756    0.9659040
#> 9  llama3.1:8b   no_example   0.7526460 0.0178505367 0.7152844 0.7900076    0.4713237    0.8957433
#> 10 llama3.1:8b lower_anchor   0.7106130 0.0203472607 0.6680256 0.7532003    0.3990588    0.8761359
#> 11 llama3.1:8b upper_anchor   0.7324645 0.0224303567 0.6855172 0.7794117    0.4397574    0.8858705
#> 12 llama3.1:8b both_anchors   0.6783881 0.0255568097 0.6248970 0.7318791    0.3482254    0.8602203
#>     n
#> 1  20
#> 2  20
#> 3  20
#> 4  20
#> 5  20
#> 6  20
#> 7  20
#> 8  20
#> 9  20
#> 10 20
#> 11 20
#> 12 20
```

Each row shows, for one combination of model and `example` level, the
mean correlation (`correlation`), its standard error (`se`) and
confidence interval (`ci_lower`, `ci_upper`), the averaged confidence
interval of a single iteration’s correlation (`avg_ci_lower`,
`avg_ci_upper`; it shows how precise one study with one answer per item
would be), and the number of items (`n`). A correlation needs at least
`min_n` items with both a rating and a criterion value (default `3`);
iterations with fewer, e.g. because of many missing answers, are left
out of the average. In the example run, single answers of the two Gemma
models correlate highly with the criterion (about .85 to .9), those of
`llama3.1:8b` clearly less (about .7).

## Compute Errors

This answers the question: *how far off are LLM ratings from the
criterion on average?* The
[`evaluate_errors()`](https://tima97.github.io/llmsim/reference/evaluate_errors.md)
function computes mean absolute error (MAE) and root mean squared error
(RMSE) — lower values indicate LLM ratings closer to the criterion.

``` r

errors <- evaluate_errors(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model", "example")
)

errors
#>          model      example      mae      rmse   n
#> 1    gemma3:4b   no_example 0.812500 1.0136567 400
#> 2    gemma3:4b lower_anchor 0.787500 1.0062306 400
#> 3    gemma3:4b upper_anchor 0.755000 1.0074721 400
#> 4    gemma3:4b both_anchors 0.747500 0.9473648 400
#> 5   gemma3:12b   no_example 0.930000 1.2379418 400
#> 6   gemma3:12b lower_anchor 0.755000 0.9746794 400
#> 7   gemma3:12b upper_anchor 0.650000 0.8185353 400
#> 8   gemma3:12b both_anchors 0.655000 0.8261356 400
#> 9  llama3.1:8b   no_example 1.512531 1.8770144 399
#> 10 llama3.1:8b lower_anchor 1.426065 1.8195541 399
#> 11 llama3.1:8b upper_anchor 1.357500 1.6963195 400
#> 12 llama3.1:8b both_anchors 1.463659 1.8394180 399
```

## Bootstrap Stability Analysis

This answers the question: *how many iterations do I need for stable
correlations?* The
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
function estimates how correlation changes as a function of the number
of averaged iterations. It repeatedly draws random subsamples of
different sizes, computes mean ratings for the items across the selected
subsamples, and then computes correlations with a criterion.

The numbers of iterations to simulate are set with `n_iter`. Without it,
the function chooses the steps 1, 2, 5, 10, 20, 50, … up to the number
of iterations you ran, plus that number itself (here 1, 2, 5, 10 and
20). Values you set yourself above the iterations you ran are dropped
with a warning. Besides the mean correlation, `boot_ci_lower` and
`boot_ci_upper` give a percentile bootstrap interval: how much this
correlation could vary from one study with `n_iter` iterations per item
to the next. With `group_by = c("model", "example")` as here, each row
is one condition. (`se`, `ci_lower` and `ci_upper` only show how
precisely the bootstrap has determined the mean; unlike in
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md),
they shrink with more `repetitions`. See
[`?boot_correlations`](https://tima97.github.io/llmsim/reference/boot_correlations.md).)

``` r

agg_results <- boot_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model", "example"),
  repetitions = 100,
  ci_level = 0.95
)

# One model and one condition, for all numbers of iterations
agg_results[agg_results$model == "llama3.1:8b" & agg_results$example == "no_example", ]
#>          model    example n_iter correlation          se  ci_lower  ci_upper boot_ci_lower
#> 41 llama3.1:8b no_example      1   0.7579033 0.008202300 0.7416281 0.7741784     0.5467360
#> 42 llama3.1:8b no_example      2   0.8319917 0.005057624 0.8219562 0.8420271     0.7182102
#> 43 llama3.1:8b no_example      5   0.8666624 0.003280144 0.8601539 0.8731709     0.8068746
#> 44 llama3.1:8b no_example     10   0.8931385 0.002198537 0.8887761 0.8975009     0.8530231
#> 45 llama3.1:8b no_example     20   0.8992071 0.001839976 0.8955561 0.9028580     0.8607630
#>    boot_ci_upper  n
#> 41     0.8765509 20
#> 42     0.9165980 20
#> 43     0.9276824 20
#> 44     0.9288788 20
#> 45     0.9309526 20
```

For `llama3.1:8b`, single answers correlate only moderately with the
criterion, but the average of 20 answers per item correlates much
higher: this model profits from more iterations. The correlations of the
Gemma models hardly change, because their single answers already agree
well with the criterion.

You can also compute the bootstrap means separately using
[`boot_means()`](https://tima97.github.io/llmsim/reference/boot_means.md),
which is useful if you want to inspect the raw per-item estimates before
correlating them:

``` r

bdf <- boot_means(
  joined,
  llm_col = "rating",
  group_by = c("model", "example"),
  n_iter = c(1, 2, 5, 10, 20),
  repetitions = 100
)

agg_results <- boot_correlations(
  joined,
  criterion_col = "gold_rating",
  boot_means_result = bdf
)
```

When `boot_means_result` is provided,
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
derives `n_iter` and `repetitions` from the data — only `criterion_col`
is needed to compute the correlations.

## Plotting

### Distribution of Ratings

Visualizes the spread of LLM ratings. Use this to check whether the
model is using the full rating scale or clustering at extremes.
`geom = "density"` draws a smoothed curve instead of bars; `bin_width`
only applies to histograms. The x axis covers the `value_range` of the
run (here 1 to 9), so ratings that no model gave show up as gaps;
`x_limits = NULL` lets ggplot2 choose the axis from the data instead. In
the example run, the models use the scale differently: `gemma3:4b`
mostly answers 3, 6 or 7, while `llama3.1:8b` rarely uses the low end of
the scale.

``` r

plot_distribution(
  joined,
  llm_col = "rating",
  facet_by = "model",
  geom = "histogram",
  bin_width = 1
)
#> plot_distribution(): x axis covers the value range of rating (1 to 9). Use x_limits = NULL to let ggplot2 choose, or x_limits = c(min, max).
```

![](getting-started_files/figure-html/unnamed-chunk-22-1.png)

### Correlation Plots

Shows how well LLM ratings align with a criterion (like human judgments)
across factor combinations. Correlations near 1 indicate strong
agreement; values near 0 or below suggest the model does not follow the
criterion. Each point is the average correlation of single iterations
(column `correlation` of
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)).
Its error bar shows how precisely this average is known (`ci_lower` to
`ci_upper`), and the gray tile behind it the average confidence interval
of a single correlation (`avg_ci_lower` to `avg_ci_upper`), which mainly
reflects the number of items. The plot takes the same arguments as
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)
and computes the table itself.

``` r

plot_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  group_by = c("model", "example"),
  color_by = "model",
  y_limits = c(-0.5, 1),
  ci_level = 0.95,
  errorbar_width = 0.1
)
```

![](getting-started_files/figure-html/unnamed-chunk-23-1.png)

### Aggregation Curves

Displays how the correlation stabilizes as more iterations are averaged
per item. Use this to determine whether your study has enough iterations
for reliable estimates — if the curve plateaus early, additional
iterations add little.

``` r

plot_boot_correlations(
  joined,
  llm_col = "rating",
  criterion_col = "gold_rating",
  n_iter = c(1, 2, 5, 10, 20),
  group_by = c("model", "example")
)
```

![](getting-started_files/figure-html/unnamed-chunk-24-1.png)

The function takes the same arguments as
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
and computes the values itself. To plot a table you already computed, so
that the plot shows exactly its numbers, pass it as
`boot_correlations_result`,
e.g. `plot_boot_correlations(boot_correlations_result = agg_results, group_by = c("model", "example"))`.
Lines with similar values are shifted slightly sideways so they do not
hide each other (`dodge_width`), and `x_scale = "log2"`, `"log10"` or
`"categorical"` changes the spacing of the x axis.

All plotting functions return `ggplot2` objects, so you can further
customize them. The package also provides
[`theme_simulation()`](https://tima97.github.io/llmsim/reference/theme_simulation.md)
– a minimal theme you can apply with `+ theme_simulation()`.

## Reproducibility

### Saving Results

Function
[`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md)
saves a complete `sim_result` into a portable `.tar.gz` archive that can
be shared or reloaded later:

``` r

archive_simulation(results, path = "my_simulation.tar.gz")

# Reload later
loaded <- read_simulation_archive("my_simulation.tar.gz")
```

The archive contains the results data frame, call configuration, seeds,
session information, and the prompt template. API keys and other
credentials are never stored. See the **Advanced Features** vignette for
details on
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md),
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md),
and
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md).

## Missingness Report

The
[`missingness_report()`](https://tima97.github.io/llmsim/reference/missingness_report.md)
function identifies model-condition combinations with a high rate of
missing schema fields, which can indicate prompt issues or model
incompatibilities. The `threshold` argument (default `0.1`) sets the NA
rate above which a group is marked as `flagged = TRUE`. For example,
`threshold = 0.05` flags any combination where more than 5% of calls
returned incomplete schema fields.

``` r

missingness_report(joined)
#>          model      example   n n_na n_out_of_range na_rate flagged
#> 1  llama3.1:8b   no_example 400    1              1  0.0025   FALSE
#> 2  llama3.1:8b lower_anchor 400    1              1  0.0025   FALSE
#> 3  llama3.1:8b both_anchors 400    1              1  0.0025   FALSE
#> 4    gemma3:4b   no_example 400    0              0  0.0000   FALSE
#> 5    gemma3:4b lower_anchor 400    0              0  0.0000   FALSE
#> 6    gemma3:4b upper_anchor 400    0              0  0.0000   FALSE
#> 7    gemma3:4b both_anchors 400    0              0  0.0000   FALSE
#> 8   gemma3:12b   no_example 400    0              0  0.0000   FALSE
#> 9   gemma3:12b lower_anchor 400    0              0  0.0000   FALSE
#> 10  gemma3:12b upper_anchor 400    0              0  0.0000   FALSE
#> 11  gemma3:12b both_anchors 400    0              0  0.0000   FALSE
#> 12 llama3.1:8b upper_anchor 400    0              0  0.0000   FALSE
missingness_report(joined, group_by = c("model", "example"), threshold = 0.05)
#>          model      example   n n_na n_out_of_range na_rate flagged
#> 1  llama3.1:8b   no_example 400    1              1  0.0025   FALSE
#> 2  llama3.1:8b lower_anchor 400    1              1  0.0025   FALSE
#> 3  llama3.1:8b both_anchors 400    1              1  0.0025   FALSE
#> 4    gemma3:4b   no_example 400    0              0  0.0000   FALSE
#> 5    gemma3:4b lower_anchor 400    0              0  0.0000   FALSE
#> 6    gemma3:4b upper_anchor 400    0              0  0.0000   FALSE
#> 7    gemma3:4b both_anchors 400    0              0  0.0000   FALSE
#> 8   gemma3:12b   no_example 400    0              0  0.0000   FALSE
#> 9   gemma3:12b lower_anchor 400    0              0  0.0000   FALSE
#> 10  gemma3:12b upper_anchor 400    0              0  0.0000   FALSE
#> 11  gemma3:12b both_anchors 400    0              0  0.0000   FALSE
#> 12 llama3.1:8b upper_anchor 400    0              0  0.0000   FALSE
```

## Setting API Keys

You can use any provider supported by `ellmer` (OpenAI, Anthropic, LM
Studio, etc.) by changing the `provider` and `host_url` arguments. API
keys are set via environment variables. To keep a key for all future R
sessions, add a line such as `OPENAI_API_KEY=sk-...` to the file
`.Renviron` in your home folder and restart R;
`usethis::edit_r_environ()` (from the package usethis) opens that file
for you. [`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html), as
below, sets the key for the current session only. Keep keys out of
scripts you share.

With OpenAI:

``` r

# Ensure API key is set (replace with your own key)
Sys.setenv(OPENAI_API_KEY = "sk-...")

# OpenAI models have their own names, so the design needs them
design_openai <- create_design(
  prompt = prompt,
  items = items,
  models = "gpt-4.1-nano",
  system_prompt = "",
  factors = factors
)

results <- llm_simulation(
  design = design_openai,
  iterations = 2,
  provider = "openai",
  response_schema = schema
)
```

Or with LM Studio running locally:

``` r

# Use the model identifier shown in LM Studio
design_lmstudio <- create_design(
  prompt = prompt,
  items = items,
  models = "google/gemma-3-4b",
  system_prompt = "",
  factors = factors
)

results <- llm_simulation(
  design = design_lmstudio,
  iterations = 2,
  provider = "lmstudio",
  host_url = "http://127.0.0.1:1234",
  response_schema = schema
)
```

The `lmstudio` provider uses
[`ellmer::chat_lmstudio()`](https://ellmer.tidyverse.org/reference/chat_lmstudio.html).
Both `host_url = "http://localhost:1234"` and
`host_url = "http://localhost:1234/v1"` work — ‘ellmer’ appends the
`/v1` itself. Before each call, ‘ellmer’ checks that LM Studio is
running and that the model is listed there, so a wrong server address or
model name stops the run before the first call.

**Using custom OpenAI-compatible servers:** Many services and
self-hosted solutions (vLLM, SGLang, OpenAI proxies, academic cloud
endpoints) expose an OpenAI-compatible API at `/v1/chat/completions`.
For these, set `provider = "openai_compatible"` and point `host_url` to
your server’s base URL:

``` r

# Replace the model name and the URL with those of your server
design_server <- create_design(
  prompt = prompt,
  items = items,
  models = "meta-llama/Llama-3.1-8B-Instruct",
  system_prompt = "",
  factors = factors
)

results <- llm_simulation(
  design = design_server,
  iterations = 10,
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

## Citation

If you use llmsim in published work, please cite it:
`citation("llmsim")` gives the reference for the version you have
installed. llmsim sends the prompts through ‘ellmer’; when you report
results, consider citing it as well (`citation("ellmer")`). The versions
a result was made with are stored in it
(`results$metadata$package_version` and
`results$metadata$ellmer_version`).

## References

Martínez, G., Molero, J. D., González, S., Conde, J., Brysbaert, M., &
Reviriego, P. (2024). Using large language models to estimate features
of multi-word expressions: Concreteness, valence, arousal. *Behavior
Research Methods, 57*(1), 5.
<https://doi.org/10.3758/s13428-024-02515-z>
