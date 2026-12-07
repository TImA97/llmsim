# Create a study design

Describes *what* your study sends to the language models: the prompt,
the items to be rated, the experimental factors, the models and the
system prompts. Pass the result to
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md),
which decides *how* the study is run (number of repetitions, provider,
saving progress, ...).

## Usage

``` r
create_design(prompt, items, models, system_prompt, factors = list())
```

## Arguments

- prompt:

  The prompt template: the text sent to the model, with placeholders in
  double curly braces, e.g. `"Rate {{item}} on a scale from 1 to 5."`.
  It can be given as:

  - one piece of text,

  - a vector of text, which is joined into one text with spaces,

  - the path to a `.md` or `.txt` file that contains the template.

  **Placeholders.** `{{item}}` is replaced by each item. `{{model}}` and
  `{{system_prompt}}` are replaced by the model name and system prompt
  of the condition. Every other placeholder, e.g. `{{style}}`, needs a
  factor of the same name in `factors`. Single braces are sent as they
  are (e.g. a JSON example such as `{"rating": 5}`); for literal double
  braces, write four: `{{{{x}}}}` reaches the model as `{{x}}`.

- items:

  The stimuli to be rated, as a vector of text, e.g.
  `c("a sunny day", "a traffic jam")`. Each item is put into the prompt
  in place of `{{item}}`.

- models:

  The names of the models to use, as a vector of text, e.g.
  `c("llama3.1:8b", "gemma3:4b")`. To use models from several providers,
  put the provider in front of the name, e.g. `"openai/gpt-4.1-nano"`
  (see the `provider` argument of
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).

- system_prompt:

  One or more system prompts, as a vector of text. A system prompt is a
  general instruction that the model receives before the actual prompt,
  e.g. `"You are a careful rater."`. Several system prompts are treated
  like a factor: every condition is run with each of them. Placeholders
  are not filled in system prompts. Long system prompts are shortened to
  labels in the result (see `max_text_length` in
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md));
  naming them gives readable labels, e.g.
  `c(neutral = "", expert = "You are an experienced rater ...")`. An
  empty system prompt (`""`) is sent as an empty system message; whether
  that changes the model's input depends on the model's chat template
  (e.g. in 'Ollama', some templates leave an empty system message out,
  others turn it into an empty turn).

- factors:

  The experimental factors, as a named list. Default
  [`list()`](https://rdrr.io/r/base/list.html) (no factors). Each name
  is a placeholder in the prompt, and each value is a vector with the
  levels (versions) of that factor, e.g.
  `list(style = c("formal", "casual"))` fills `{{style}}` once with
  `"formal"` and once with `"casual"`.

  **Labels for long levels.** You can name the levels, e.g.
  `list(example = c(none = "", long = "Example: a holiday is rated 5."))`.
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  uses these names as short labels when the levels are too long to store
  in every row of the result (see its `max_text_length` argument).

  **Rules.** The levels of a factor must all be different. Factor names
  must differ from the built-in columns of the design and the result:
  `item`, `condition_id`, `simulation_id`, `model`, `system_prompt`,
  `temperature`, `item_id`, `iteration`, `number_of_retries`,
  `iteration_start_time`, `duration_ms`, `tokens_in`, `tokens_out`,
  `cost_usd`, `energy_kwh_share`, `failure_reason`, `failure_response`
  and `seed`. In particular, `temperature` cannot be a factor or a
  placeholder; set it with the `ellmer_params` argument of
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).

## Value

A `sim_design` object, a list with two parts:

- `design`: the condition grid, a data frame with one row per condition.
  Columns: `condition_id` (row number), `item_id` (the position of the
  item in `items`), `system_prompt`, one column per factor, and `model`.

- `metadata`: the prompt template, items, models, system prompts,
  factors and the labels of the factor levels.

## Details

The design crosses all its parts: every item is combined with every
factor level, every system prompt and every model. Each combination is
one *condition*. The list of all conditions is the *condition grid*,
stored in `design$design`. Check the design with
[`print()`](https://rdrr.io/r/base/print.html),
[`show_prompts()`](https://tima97.github.io/llmsim/reference/show_prompts.md)
or
[`expand_design()`](https://tima97.github.io/llmsim/reference/expand_design.md)
before you start a run.

## Checks

`create_design()` stops with an error only if the prompt uses a
placeholder that is not defined (or the inputs are invalid, e.g. a
factor with duplicated levels).

It gives a warning, and still returns the design, if

- the prompt has no `{{item}}` (all items would get the same prompt);

- a factor is not used in the prompt (its levels would give identical
  prompts);

- a system prompt contains `{{...}}` (placeholders are not filled
  there);

- items, models or system prompts contain duplicates;

- a filled prompt contains two or more spaces in a row. This often comes
  from an empty factor level, e.g. `"Rate {{example}} this"` with
  `example = ""`; put the space into the level instead:
  `"Rate {{example}}this"` with `example = c("", "carefully ")`. Only
  spaces between two words count: line breaks, indentation at the start
  of a line and spaces at the end of a line do not.

## Examples

``` r
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
  items = c("Item A", "Item B", "Item C"),
  models = c("llama3.1:8b", "gemma3:4b"),
  system_prompt = "You are a helpful rater.",
  factors = list(style = c("formal", "casual"))
)
print(design)
#> sim_design object
#>   Number of conditions: 12
#>   Models              : llama3.1:8b, gemma3:4b
#>   Items               : 3
#>   System Prompts      : 1
#>   Factors:
#>     style: 2 levels: formal, casual
show_prompts(design)
#>  [1] "Rate Item A on a scale of 1-5. Answer in a formal tone."
#>  [2] "Rate Item B on a scale of 1-5. Answer in a formal tone."
#>  [3] "Rate Item C on a scale of 1-5. Answer in a formal tone."
#>  [4] "Rate Item A on a scale of 1-5. Answer in a casual tone."
#>  [5] "Rate Item B on a scale of 1-5. Answer in a casual tone."
#>  [6] "Rate Item C on a scale of 1-5. Answer in a casual tone."
#>  [7] "Rate Item A on a scale of 1-5. Answer in a formal tone."
#>  [8] "Rate Item B on a scale of 1-5. Answer in a formal tone."
#>  [9] "Rate Item C on a scale of 1-5. Answer in a formal tone."
#> [10] "Rate Item A on a scale of 1-5. Answer in a casual tone."
#> [11] "Rate Item B on a scale of 1-5. Answer in a casual tone."
#> [12] "Rate Item C on a scale of 1-5. Answer in a casual tone."
```
