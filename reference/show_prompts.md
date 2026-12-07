# Show the prompts of a study design

Fills the prompt template for every condition of a design, so you can
read the exact text the models will receive before you start a run. The
system prompts are sent separately and are not shown here (unless the
template itself contains `{{system_prompt}}`).

## Usage

``` r
show_prompts(x, ...)

# S3 method for class 'sim_design'
show_prompts(x, ...)
```

## Arguments

- x:

  A study design, created with
  [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md).

- ...:

  Not used.

## Value

A vector of text with one filled prompt per condition, in the order of
the rows of `design$design`. The design itself is not changed.

## Examples

``` r
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5. {{example}}",
  items = c("happy day", "dark cloud"),
  models = "llama3.1:8b",
  system_prompt = "",
  factors = list(example = c(none = "", anchor = "Examples: vacation is 5."))
)
show_prompts(design)
#> [1] "Rate happy day on a scale of 1-5. "                         
#> [2] "Rate dark cloud on a scale of 1-5. "                        
#> [3] "Rate happy day on a scale of 1-5. Examples: vacation is 5." 
#> [4] "Rate dark cloud on a scale of 1-5. Examples: vacation is 5."
```
