# Correlate model ratings with criterion values

This function answers how closely a model's ratings agree with the
criterion, i.e. a reference value for each item such as a human rating
or a known true value. It does so with a Pearson correlation across
items: a value near `1` means the model orders the items much like the
criterion does, a value near `0` means there is no relation.

The correlation is computed for one iteration at a time (an iteration is
one repetition of every call; see
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md))
and then averaged. The result therefore tells you how well a *single*
answer per item agrees with the criterion. To see how agreement improves
when you average several answers per item, use
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md).

Run
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
first, so that the result contains the criterion values (a reference
value for each item, e.g. human ratings or known true values).

## Usage

``` r
evaluate_correlations(
  sim_result,
  llm_col,
  criterion_col,
  group_by = NULL,
  ci_level = 0.95,
  min_n = 3
)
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
  settings, such as the prompt). Give e.g. `"model"` to average over all
  other settings, or `c("model", "style")` to keep only the factor
  `style` apart. `"item"` (the column `item_id`) is accepted but not
  useful here, because each correlation is computed across the items.

- ci_level:

  Confidence level of the intervals, a number between `0` and `1`.
  Default `0.95` (95 percent intervals).

- min_n:

  Smallest number of items (with both a model and a criterion value)
  needed to compute a correlation, a whole number of at least 3 (with
  two items, every correlation is -1 or 1). Default `3`.

## Value

A data frame with one row per `group_by` combination and these columns
(see Details):

- the `group_by` columns;

- `correlation`: the average correlation of single iterations with the
  criterion;

- `se`: standard error of `correlation`;

- `ci_lower`, `ci_upper`: confidence interval of `correlation`, based on
  `se`;

- `avg_ci_lower`, `avg_ci_upper`: the confidence intervals of the single
  iterations' correlations, averaged (the typical uncertainty of one
  iteration's correlation, not an interval for `correlation`);

- `n`: the largest number of items used in a single correlation.

[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
uses the same names, but its `se` and `ci_lower`/`ci_upper` describe the
precision of the bootstrap, not the variation between iterations (see
its Details).

## Details

**How the values are computed.** The data are split into the smallest
units that belong together: one iteration of one condition. A condition
here is one combination of model, system prompt and factor levels (and
temperature, where it differs between the runs of a combined result),
plus the run (`simulation_id`) in a combined result; unlike
`condition_id`, it does not include the item, because the correlation is
computed across items. The `group_by` columns are added to this split as
well. Within each unit, the model's ratings of all items are correlated
with the criterion ratings of the same items. The correlations of all
units that share the same `group_by` values are then averaged. With the
default `group_by = NULL`, every combination of model and varied
settings is its own group (and every run, when the runs of a combined
result differ in other settings), so only iterations are averaged. With
`group_by = "model"`, you get one correlation per model, averaged over
all its system prompts and factor levels.

**Precision of the average (`se`, `ci_lower`, `ci_upper`).** `se` is the
standard error of `correlation`: the standard deviation of the single
correlations divided by the square root of their number. It shows how
precisely the average is estimated from the iterations you ran and
shrinks as you run more iterations. `ci_lower` and `ci_upper` are a
confidence interval for `correlation`: `correlation` plus or minus a t
quantile (with the number of single correlations minus one degrees of
freedom) times `se`, kept between `-1` and `1`.

**Uncertainty of a single correlation (`avg_ci_lower`,
`avg_ci_upper`).** Each single correlation also gets its own confidence
interval from
[`stats::cor.test()`](https://rdrr.io/r/stats/cor.test.html), which
depends mainly on the number of items. `avg_ci_lower` and `avg_ci_upper`
are the averages of these bounds: the typical confidence interval of the
correlation of one iteration, i.e. of a study that asked the model once
per item. Unlike `ci_lower` and `ci_upper`, they do not get narrower
with more iterations.
[`cor.test()`](https://rdrr.io/r/stats/cor.test.html) gives no interval
for 3 or fewer items; these bounds are `NA` then.

**Too few items.** A unit with fewer than `min_n` items that have both a
model rating and a criterion value gets no correlation (`NA`). Such
units are left out of the averages. If every unit of a group is `NA`,
the whole row is `NA`.

## See also

[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
for correlations of ratings averaged over several iterations,
[`evaluate_errors()`](https://tima97.github.io/llmsim/reference/evaluate_errors.md)
for the size of rating differences,
[`plot_correlations()`](https://tima97.github.io/llmsim/reference/plot_correlations.md)
to plot the result.

## Examples

``` r
joined <- join_criterion(example_sim, example_criterion,
                         key_col = "item_text", add_cols = "gold_rating")

# One average correlation per model and level of the factor `example`
# (the default: model and every varied setting)
evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")
#>          model      example correlation          se  ci_lower  ci_upper
#> 1    gemma3:4b   no_example   0.8945528 0.001691025 0.8910134 0.8980921
#> 2    gemma3:4b lower_anchor   0.8590241 0.002432732 0.8539323 0.8641158
#> 3    gemma3:4b upper_anchor   0.9159391 0.003664473 0.9082693 0.9236089
#> 4    gemma3:4b both_anchors   0.8768454 0.003186200 0.8701766 0.8835142
#> 5   gemma3:12b   no_example   0.8528291 0.004479576 0.8434532 0.8622049
#> 6   gemma3:12b lower_anchor   0.8952970 0.005288684 0.8842277 0.9063663
#> 7   gemma3:12b upper_anchor   0.9190705 0.002091487 0.9146930 0.9234481
#> 8   gemma3:12b both_anchors   0.8946862 0.005305094 0.8835825 0.9057898
#> 9  llama3.1:8b   no_example   0.7526460 0.017850537 0.7152844 0.7900076
#> 10 llama3.1:8b lower_anchor   0.7060760 0.029364182 0.6446161 0.7675360
#> 11 llama3.1:8b upper_anchor   0.7882464 0.023060965 0.7399792 0.8365135
#> 12 llama3.1:8b both_anchors   0.7160811 0.022922762 0.6681032 0.7640590
#>    avg_ci_lower avg_ci_upper  n
#> 1     0.7483088    0.9578792 20
#> 2     0.6720931    0.9430402 20
#> 3     0.7965188    0.9666209 20
#> 4     0.7100066    0.9505111 20
#> 5     0.6595742    0.9403826 20
#> 6     0.7507058    0.9581234 20
#> 7     0.8033711    0.9679170 20
#> 8     0.7493775    0.9578714 20
#> 9     0.4713237    0.8957433 20
#> 10    0.3999020    0.8724114 20
#> 11    0.5420314    0.9108616 20
#> 12    0.4105924    0.8784081 20

# One average correlation per model, averaged over the factor levels
evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                     group_by = "model")
#>         model correlation          se  ci_lower  ci_upper avg_ci_lower
#> 1   gemma3:4b   0.8865903 0.002752683 0.8811113 0.8920694    0.7317318
#> 2  gemma3:12b   0.8904707 0.003470698 0.8835624 0.8973789    0.7407572
#> 3 llama3.1:8b   0.7407624 0.012161006 0.7165565 0.7649683    0.4559624
#>   avg_ci_upper  n
#> 1    0.9545129 20
#> 2    0.9560736 20
#> 3    0.8893561 20
```
