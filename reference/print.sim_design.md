# Print an overview of a study design

Shows the number of conditions, the models, the number of items and
system prompts, and the levels of each factor. Factor levels are shown
as they will appear in the result of
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
(with its default `max_text_length = 20`): their texts if all levels of
the factor are at most 20 characters long, otherwise their labels (the
names you gave them, or the factor name plus a number, e.g.
`example_1`). Levels longer than 25 characters are shortened.

## Usage

``` r
# S3 method for class 'sim_design'
print(x, max_labels = 10, ...)
```

## Arguments

- x:

  A study design, created with
  [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md).

- max_labels:

  How many levels to show per factor at most: a whole number of 0 or
  more. Default `10`. If a factor has more levels, the first
  `max_labels` are shown, followed by `...`; with `0`, only the number
  of levels is shown.

- ...:

  Not used.

## Value

The design, invisibly (it is not printed again).

## Examples

``` r
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
  items = c("Item A", "Item B"),
  models = "llama3.1:8b",
  system_prompt = "You are a helpful rater.",
  factors = list(style = c(formal = "formal", casual = "casual"))
)
design
#> sim_design object
#>   Number of conditions: 4
#>   Models              : llama3.1:8b
#>   Items               : 2
#>   System Prompts      : 1
#>   Factors:
#>     style: 2 levels: formal, casual
print(design, max_labels = 1)
#> sim_design object
#>   Number of conditions: 4
#>   Models              : llama3.1:8b
#>   Items               : 2
#>   System Prompts      : 1
#>   Factors:
#>     style: 2 levels: formal, ...
```
