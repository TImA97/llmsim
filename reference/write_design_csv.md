# Save the conditions of a design as a CSV file

Writes the table from
[`expand_design()`](https://tima97.github.io/llmsim/reference/expand_design.md)
to a CSV file, which you can open in a spreadsheet program, e.g. to
check the prompts or to share the design with others.

## Usage

``` r
write_design_csv(
  design,
  path,
  include_prompts = TRUE,
  labels = FALSE,
  max_text_length = 20
)
```

## Arguments

- design:

  A study design, created with
  [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md).

- path:

  Where to save the file, as text, e.g. `"my_design.csv"`. An existing
  file is overwritten.

- include_prompts:

  `TRUE` or `FALSE`. With `TRUE` (default), the file contains a column
  `filled_prompt` with the complete prompt of each condition.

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

The `path`, invisibly (it is not printed).

## Examples

``` r
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5.",
  items = c("happy day", "dark cloud"),
  models = c("llama3"),
  system_prompt = "You are a helpful assistant."
)
# Written to a temporary folder here; use a path of your choice
path <- write_design_csv(design, path = file.path(tempdir(), "my_design.csv"))
read.csv(path)
#>   condition_id item_id                system_prompt  model  item_text
#> 1            1       1 You are a helpful assistant. llama3  happy day
#> 2            2       2 You are a helpful assistant. llama3 dark cloud
#>                        filled_prompt
#> 1  Rate happy day on a scale of 1-5.
#> 2 Rate dark cloud on a scale of 1-5.
```
