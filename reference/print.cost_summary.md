# Print a cost summary

Prints the tables made by
[`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md):
usage per group and in total, the extrapolation table (if any), and the
total run time. Costs are shown in US dollars, energy in kilowatt hours
(`kWh`) and durations in seconds. Missing values are shown as `NA`.
Group names longer than 30 characters are shortened.

## Usage

``` r
# S3 method for class 'cost_summary'
print(x, ...)
```

## Arguments

- x:

  A `cost_summary` object from
  [`cost_summary()`](https://tima97.github.io/llmsim/reference/cost_summary.md).

- ...:

  Not used.

## Value

`x`, unchanged and invisibly.

## Examples

``` r
cs <- cost_summary(example_sim, extrapolate = NULL)
print(cs)
#> Cost summary
#>   group                 n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b               1,600            0     16,048      14,400          NA         NA     0.0214kWh     399.0s      0.2s
#>   gemma3:12b              1,600            0     16,048      26,639          NA         NA     0.0478kWh     632.8s      0.4s
#>   llama3.1:8b             1,600            0      3,848      15,330          NA         NA     0.0229kWh     386.9s      0.2s
#>   Total                   4,800            0     35,944      56,369          NA         NA     0.0922kWh    1418.7s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1699.9 seconds
```
