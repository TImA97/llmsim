# Report missing answers

This function answers which models or conditions often fail to give a
usable answer. A call counts as missing when at least one field of your
`response_schema` (e.g. `rating`) is empty (`NA`), for example because
the request failed or the answer did not fit the schema. It counts such
calls per group and flags groups with many of them.

Use it after a run to spot models or prompt variants that do not work
well. Missing answers can bias results if they happen more often for
some items or conditions than for others. The column `failure_reason` of
the result tells you why a call failed.

## Usage

``` r
missingness_report(sim_result, group_by = NULL, threshold = 0.1)
```

## Arguments

- sim_result:

  A `sim_result` object returned by
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).

- group_by:

  Names of the columns to count missing answers for, as a character
  vector, e.g. `c("model", "system_prompt")`. Default `NULL`: `model`
  plus every setting that was varied, i.e. the factors of your design
  and `system_prompt` where they have more than one value in the data
  (`temperature` only where it differs, e.g. between the runs of a
  combined result; `simulation_id` where the runs differ in other
  settings, such as the prompt). `"item"` stands for the column
  `item_id`.

- threshold:

  Share of missing answers above which a group is flagged, a number
  between `0` and `1`. Default `0.1` (more than 10 percent missing).

## Value

A data frame with one row per `group_by` combination, sorted from the
highest share of missing answers to the lowest, with these columns:

- the `group_by` columns;

- `n`: number of calls;

- `n_na`: number of calls with at least one missing schema field;

- `n_out_of_range`: number of calls where at least one numeric answer
  was rejected because it lay outside a `value_range` (set in
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  or applied later with
  [`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md));
  these are also counted in `n_na`, because the value becomes `NA`;

- `na_rate`: `n_na` divided by `n`;

- `flagged`: `TRUE` if `na_rate` is above `threshold`.

## Details

Columns added by the package (e.g. `tokens_in`), factor columns,
`simulation_id` and criterion columns added by
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
are ignored. All other columns are checked; in a result of
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
these are the fields of your `response_schema`.

## Examples

``` r
# Missing answers per model and level of `example`
missingness_report(example_sim)
#>          model      example   n n_na n_out_of_range na_rate flagged
#> 1  llama3.1:8b   no_example 400    1              1  0.0025   FALSE
#> 2  llama3.1:8b lower_anchor 400    1              1  0.0025   FALSE
#> 3  llama3.1:8b both_anchors 400    1              1  0.0025   FALSE
#> 4    gemma3:4b   no_example 400    0              0  0.0000   FALSE
#> 5    gemma3:4b lower_anchor 400    0              0  0.0000   FALSE
#> 6    gemma3:4b upper_anchor 400    0              0  0.0000   FALSE
#> 7    gemma3:4b both_anchors 400    0              0  0.0000   FALSE
#> 8   gemma3:12b   no_example 400    0              0  0.0000   FALSE
#> 9   gemma3:12b lower_anchor 400    0              0  0.0000   FALSE
#> 10  gemma3:12b upper_anchor 400    0              0  0.0000   FALSE
#> 11  gemma3:12b both_anchors 400    0              0  0.0000   FALSE
#> 12 llama3.1:8b upper_anchor 400    0              0  0.0000   FALSE

# Per model only, flagging models with more than 1% missing answers
missingness_report(example_sim, group_by = "model", threshold = 0.01)
#>         model    n n_na n_out_of_range  na_rate flagged
#> 1 llama3.1:8b 1600    3              3 0.001875   FALSE
#> 2   gemma3:4b 1600    0              0 0.000000   FALSE
#> 3  gemma3:12b 1600    0              0 0.000000   FALSE
```
