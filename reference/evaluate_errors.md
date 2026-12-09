# Measure how far model ratings are from criterion values

This function answers how large the typical difference is between a
model's rating and the criterion value of the same item (e.g. a human
rating or the true value). A correlation (see
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md))
only shows whether the model orders the items like the criterion does.
Error measures also show whether the model rates too high or too low
overall, in the units of the rating scale.

Run
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
first, so that the result contains the criterion values (a reference
value for each item, e.g. human ratings or known true values).

## Usage

``` r
evaluate_errors(sim_result, llm_col, criterion_col, group_by = NULL)
```

## Arguments

- sim_result:

  A `sim_result` object returned by
  [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md),
  i.e. a simulation result with criterion columns added.

- llm_col:

  Name of the column that holds the model's ratings, as a string. This
  is a field of your `response_schema`, e.g. `"rating"`.

- criterion_col:

  Name of the criterion column to compare with, as a string, e.g.
  `"gold_rating"`. It must be one of the columns added by
  [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md).

- group_by:

  Names of the columns to report results for, as a character vector. You
  get one row per combination of their values. Default `NULL`: `model`
  plus every setting that was varied, i.e. the factors of your design
  and `system_prompt` where they have more than one value in the data
  (`temperature` only where it differs, e.g. between the runs of a
  combined result; `simulation_id` where the runs differ in other
  settings, such as the prompt). Give e.g. `"model"` to pool all other
  settings, or `c("model", "item")` for the errors of each model on each
  item; `"item"` stands for the column `item_id`.

## Value

A data frame with one row per `group_by` combination and these columns:

- the `group_by` columns;

- `mae`: mean absolute error;

- `rmse`: root mean square error;

- `n`: number of calls used (those with both a model and a criterion
  rating). `mae` and `rmse` are `NA` when `n` is `0`.

## Details

**The two measures.** For every model call, the difference between the
model's rating and the criterion value of that item is computed.

- MAE (mean absolute error) is the average size of these differences,
  ignoring their sign. An MAE of `0.5` on a 1-5 scale means the model is
  off by half a scale point on average.

- RMSE (root mean square error) squares the differences, averages them
  and takes the square root. Large differences count more than in the
  MAE, so an RMSE well above the MAE points to a few large misses.

**Which calls are pooled.** All calls with the same `group_by` values
are pooled, across all iterations, items and any conditions not named in
`group_by`. With the default `group_by = NULL`, every combination of
model and varied settings is its own group, so the MAE covers its
iterations and items. With `group_by = "model"`, the MAE of a model
covers all its system prompts, factor levels and iterations. Calls
without a model rating or without a criterion value are left out.

## See also

[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)
for agreement in the order of the items.

## Examples

``` r
joined <- join_criterion(example_sim, example_criterion,
                         key_col = "item_text", add_cols = "gold_rating")
evaluate_errors(joined, llm_col = "rating", criterion_col = "gold_rating")
#>          model      example      mae      rmse   n
#> 1    gemma3:4b   no_example 0.812500 1.0136567 400
#> 2    gemma3:4b lower_anchor 0.832500 1.0452272 400
#> 3    gemma3:4b upper_anchor 0.832500 1.0161201 400
#> 4    gemma3:4b both_anchors 0.780000 1.0000000 400
#> 5   gemma3:12b   no_example 0.930000 1.2379418 400
#> 6   gemma3:12b lower_anchor 0.892500 1.1213831 400
#> 7   gemma3:12b upper_anchor 0.740000 0.9069179 400
#> 8   gemma3:12b both_anchors 0.692500 0.9041571 400
#> 9  llama3.1:8b   no_example 1.512531 1.8770144 399
#> 10 llama3.1:8b lower_anchor 1.562500 1.9672316 400
#> 11 llama3.1:8b upper_anchor 1.070000 1.3592277 400
#> 12 llama3.1:8b both_anchors 1.451128 1.8475751 399
```
