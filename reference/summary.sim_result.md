# Summarize the responses of a result

Prints a detailed summary of a simulation result: when and with which
software it ran, which models, items and factors it used, how many
responses are missing, and descriptive statistics of the answers. Use
`summary(res)` for a first look at the numbers after a run.

## Usage

``` r
# S3 method for class 'sim_result'
summary(object, remove_outliers = FALSE, n_sd = 10, ...)
```

## Arguments

- object:

  A result from
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  (a `sim_result` object).

- remove_outliers:

  `TRUE` or `FALSE`. If `TRUE`, outliers are left out of the statistics
  (see Details). Default `FALSE`.

- n_sd:

  A number \>= 0: how many standard deviations from the model's mean a
  value must be to count as an outlier. Only used when
  `remove_outliers = TRUE`. Default `10`, which removes only extreme
  values; e.g. `n_sd = 3` is stricter.

- ...:

  Not used.

## Value

Invisibly, a list with `data` (the result's data table, without the
outlier rows when `remove_outliers = TRUE`) and `metadata` (the result's
metadata). The summary itself is printed.

## Details

The summary has these parts:

**Run information.** Package and R version, start and end time,
duration, measured energy (if any), number of items and iterations,
models and factors. For a combined result, one line per original run.

**Missingness report.** How many responses are missing, as returned by
[`missingness_report()`](https://tima97.github.io/llmsim/reference/missingness_report.md).

**Summary statistics.** For each numeric response column (e.g.
`rating`): mean, median (`med`), standard deviation (`sd`), standard
error (`se`) and a 95% confidence interval (mean plus or minus the t
quantile with n - 1 degrees of freedom times the standard error, as in
[`aggregate_simulation()`](https://tima97.github.io/llmsim/reference/aggregate_simulation.md)),
over all rows.

**Per-factor breakdowns.** The same statistics separately for each level
of `model`, `temperature`, `system_prompt` and your own factors. Columns
with only one level are skipped.

**Slimmed factors.** Factors whose long level texts were replaced by
short labels in the data (see `max_text_length` in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).

**Outliers.** An outlier is a value far away from the other values. With
`remove_outliers = TRUE`, a value counts as an outlier if it is more
than `n_sd` standard deviations away from the mean of its model
(computed separately for each model and each numeric response column). A
row is removed if any of its values is an outlier. Removal affects only
the summary statistics and per-factor breakdowns, not the missingness
report, and never changes the result itself.

## See also

[`aggregate_simulation()`](https://tima97.github.io/llmsim/reference/aggregate_simulation.md)
for a table of summary values per group (e.g. one mean per item and
model) to use in further analyses.

## Examples

``` r
summary(example_sim)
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
#> 
summary(example_sim, remove_outliers = TRUE, n_sd = 3)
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
#> 
```
