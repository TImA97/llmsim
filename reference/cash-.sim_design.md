# Get parts of a study design with `$`

`design$design` returns the condition grid and `design$metadata` the
list of settings. Any other name is looked up in this order:

- a column of the condition grid, e.g. `design$model` (one value per
  condition),

- otherwise a part of the settings, e.g. `design$models`,
  `design$items`, `design$prompt` or `design$factors`.

## Usage

``` r
# S3 method for class 'sim_design'
x$name
```

## Arguments

- x:

  A study design, created with
  [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md).

- name:

  The name of a column or setting.

## Value

The column or setting, or `NULL` if neither exists.

## Details

Note the difference: `design$model` has one entry per condition, while
`design$models` lists each model once.

## Examples

``` r
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
  items = c("Item A", "Item B"),
  models = "llama3.1:8b",
  system_prompt = "You are a helpful rater.",
  factors = list(style = c(formal = "formal", casual = "casual"))
)
design$design     # the condition grid
#>   condition_id item_id            system_prompt  style       model
#> 1            1       1 You are a helpful rater. formal llama3.1:8b
#> 2            2       2 You are a helpful rater. formal llama3.1:8b
#> 3            3       1 You are a helpful rater. casual llama3.1:8b
#> 4            4       2 You are a helpful rater. casual llama3.1:8b
design$metadata$items
#> [1] "Item A" "Item B"
design$model      # a column of the grid
#> [1] "llama3.1:8b" "llama3.1:8b" "llama3.1:8b" "llama3.1:8b"
```
