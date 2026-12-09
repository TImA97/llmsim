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
#>   gemma3:4b               1,600            0     16,088      14,400          NA         NA     0.0220kWh     403.2s      0.3s
#>   gemma3:12b              1,600            0     16,088      27,774          NA         NA     0.0486kWh     633.1s      0.4s
#>   llama3.1:8b             1,600            0      3,850      15,476          NA         NA     0.0227kWh     385.1s      0.2s
#>   Total                   4,800            0     36,026      57,650          NA         NA     0.0933kWh    1421.4s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1689.2 seconds
```
