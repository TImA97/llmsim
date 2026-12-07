# Show the condition grid with item texts and prompts

Returns the conditions of a design as a table that is easy to read: the
condition grid (`design$design`) plus the text of each item and,
optionally, the complete prompt the model will receive. Use it to check
a design before running it, or to look up what an `item_id` stands for.

## Usage

``` r
expand_design(
  design,
  include_prompts = TRUE,
  labels = FALSE,
  max_text_length = 20
)
```

## Arguments

- design:

  A study design, created with
  [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md).

- include_prompts:

  `TRUE` or `FALSE`. With `TRUE` (default), a column `filled_prompt` is
  added with the complete prompt, i.e. the template with all
  placeholders filled in.

- labels:

  `TRUE` or `FALSE`. With `FALSE` (default), the system prompt and
  factor columns hold the full texts. With `TRUE`, they show the values
  as they will appear in the result of
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md):
  a factor with a level longer than `max_text_length` characters shows
  the labels of its levels (their names, or e.g. `example_1`), and long
  system prompts are shown the same way (their names, or
  `system_prompt_1`, ...). Short texts and numbers stay as they are, and
  the columns are R factors in the order of the design, as in the
  result. This makes long designs easier to read, e.g. with
  [`View()`](https://rdrr.io/r/utils/View.html). `item_text` and
  `filled_prompt` always hold the full texts.

- max_text_length:

  Only used with `labels = TRUE`: the `max_text_length` of the run, a
  number of `0` or more. Default `20`, the default of
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).
  `0` keeps all full texts.

## Value

A data frame with one row per condition. It has the columns of the
condition grid (`condition_id`, `item_id`, `system_prompt`, one column
per factor, `model`), plus `item_text` and, if requested,
`filled_prompt`.

## Examples

``` r
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5. {{example}}",
  items = c("happy day", "dark cloud"),
  models = c("llama3"),
  system_prompt = "You are a helpful assistant.",
  factors = list(example = c("", "Examples: vacation is 5."))
)
expand_design(design)
#>   condition_id item_id                system_prompt                  example
#> 1            1       1 You are a helpful assistant.                         
#> 2            2       2 You are a helpful assistant.                         
#> 3            3       1 You are a helpful assistant. Examples: vacation is 5.
#> 4            4       2 You are a helpful assistant. Examples: vacation is 5.
#>    model  item_text                                               filled_prompt
#> 1 llama3  happy day                          Rate happy day on a scale of 1-5. 
#> 2 llama3 dark cloud                         Rate dark cloud on a scale of 1-5. 
#> 3 llama3  happy day  Rate happy day on a scale of 1-5. Examples: vacation is 5.
#> 4 llama3 dark cloud Rate dark cloud on a scale of 1-5. Examples: vacation is 5.

# Labels instead of long texts, without the prompts: a compact overview
expand_design(design, labels = TRUE, include_prompts = FALSE)
#>   condition_id item_id   system_prompt   example  model  item_text
#> 1            1       1 system_prompt_1 example_1 llama3  happy day
#> 2            2       2 system_prompt_1 example_1 llama3 dark cloud
#> 3            3       1 system_prompt_1 example_2 llama3  happy day
#> 4            4       2 system_prompt_1 example_2 llama3 dark cloud
```
