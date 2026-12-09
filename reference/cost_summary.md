# Summarize cost, tokens, time and energy of a run

Shows what a run used: number of calls, tokens, money, time and energy,
per model (or per any other grouping) and in total. It also estimates
what a larger run would use. Use this after a small test run to decide
how many iterations you can afford.

## Usage

``` r
cost_summary(sim_result, group_by = "model", extrapolate = c(2, 5, 10))
```

## Arguments

- sim_result:

  A result from
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  (a `sim_result` object).

- group_by:

  Names of the data columns to group by, as a character vector. One
  table row is made per combination of their values. Default `"model"`;
  e.g. `c("model", "example")` splits further by the factor `example`.
  `"item"` stands for the column `item_id`.

- extrapolate:

  Numbers to multiply the totals with for the extrapolation table (see
  above). Default `c(2, 5, 10)`. Use `NULL` to leave the table out.

## Value

A `cost_summary` object, which prints as tables. It is a list with these
elements:

- `summary`: a data frame with one row per group plus a `"Total"` row,
  with columns `group`, `n` (number of calls), `n_with_cost`,
  `total_tokens_in`, `total_tokens_out`, `total_cost_usd`,
  `mean_cost_usd`, `total_energy_kwh` (divide by `n` for the energy per
  call), `total_duration_s` and `mean_duration_s` (seconds the calls
  took).

- `extrapolation`: a data frame with one row per factor in `extrapolate`
  (labeled e.g. `"5x"`) and the same columns. Left out when
  `extrapolate = NULL`.

- `wall_clock`: the total run time in seconds, from start to end of the
  run (one value per run for a combined result).

## Details

**Tokens** are the pieces of text a model reads and writes; providers
charge by them. `tokens_in` counts the prompt, `tokens_out` the answer.
Both are the counts the provider reports. How tokens are counted may
change with Ollama versions, for example.

**Cost** in US dollars is the price that `ellmer` reports for each call.
It is often missing (`NA`), e.g. for local models (Ollama, LM Studio) or
models without a known price. `n_with_cost` tells you how many calls
have a cost.

**Energy** in kilowatt hours is available only when energy was measured
during the run (see `track_energy` in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md));
otherwise it is `NA`.

**Extrapolation** means estimating a larger run from this one. The
extrapolation table multiplies the totals by each factor in
`extrapolate`: factor `5` shows the expected use of a run with five
times as many calls, e.g. 50 instead of 10 iterations.

Projected costs are computed per model: the mean cost of the model's
calls that have a cost, times its projected number of calls. A model's
calls without a reported cost therefore count as its average calls, and
models without any cost (e.g. local models, which are free) add nothing.
Tokens, duration and energy are the observed totals times the factor.

## Examples

``` r
cost_summary(example_sim)
#> Cost summary
#>   group                 n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b               1,600            0     16,088      14,400          NA         NA     0.0220kWh     403.2s      0.3s
#>   gemma3:12b              1,600            0     16,088      27,774          NA         NA     0.0486kWh     633.1s      0.4s
#>   llama3.1:8b             1,600            0      3,850      15,476          NA         NA     0.0227kWh     385.1s      0.2s
#>   Total                   4,800            0     36,026      57,650          NA         NA     0.0933kWh    1421.4s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Extrapolated costs (Total x factor)
#>   factor                n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------
#>   2x                      9,600            0     72,052     115,300          NA         NA     0.1866kWh    2842.8s      0.3s
#>   5x                     24,000            0    180,130     288,250          NA         NA     0.4664kWh    7107.1s      0.3s
#>   10x                    48,000            0    360,260     576,500          NA         NA     0.9328kWh   14214.1s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1689.2 seconds
cost_summary(example_sim, group_by = c("model", "example"), extrapolate = NULL)
#> Cost summary
#>   group                       n_calls  n_with_cost  tokens_in  tokens_out  total_cost  mean_cost  total_energy  total_dur  mean_dur
#> -----------------------------------------------------------------------------------------------------------------------------------
#>   gemma3:4b / no_example          400            0      3,632       3,600          NA         NA     0.0055kWh     102.5s      0.3s
#>   gemma3:4b / lower_anchor        400            0      4,032       3,600          NA         NA     0.0054kWh      99.4s      0.2s
#>   gemma3:4b / upper_anchor        400            0      4,012       3,600          NA         NA     0.0055kWh     100.2s      0.3s
#>   gemma3:4b / both_anchors        400            0      4,412       3,600          NA         NA     0.0055kWh     101.1s      0.3s
#>   gemma3:12b / no_example         400            0      3,632       6,657          NA         NA     0.0121kWh     155.4s      0.4s
#>   gemma3:12b / lower_anchor       400            0      4,032       7,253          NA         NA     0.0126kWh     163.4s      0.4s
#>   gemma3:12b / upper_anchor       400            0      4,012       6,511          NA         NA     0.0114kWh     150.9s      0.4s
#>   gemma3:12b / both_anchors       400            0      4,412       7,353          NA         NA     0.0125kWh     163.3s      0.4s
#>   llama3.1:8b / no_example        400            0        984       3,708          NA         NA     0.0057kWh      95.7s      0.2s
#>   llama3.1:8b / lower_anchor      400            0        956       4,046          NA         NA     0.0057kWh      96.5s      0.2s
#>   llama3.1:8b / upper_anchor      400            0        945       3,792          NA         NA     0.0056kWh      95.9s      0.2s
#>   llama3.1:8b / both_anchors      400            0        965       3,930          NA         NA     0.0058kWh      96.9s      0.2s
#>   Total                         4,800            0     36,026      57,650          NA         NA     0.0933kWh    1421.4s      0.3s
#> -----------------------------------------------------------------------------------------------------------------------------------
#> 
#> Wall-clock time: 1689.2 seconds
```
