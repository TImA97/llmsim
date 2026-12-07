# Summarize ratings per item, model or condition

This function answers what the average rating of each item is and how
certain that average is. It groups the model calls, e.g. by item or by
model, and summarizes each answer column per group. By default it
reports the mean with its standard error and confidence interval.

Use it to get one value per item (for example to compare with criterion
values yourself), to compare models or prompt variants, or to apply your
own summary such as the median.

## Usage

``` r
aggregate_simulation(
  sim_result,
  group_by = NULL,
  cols = NULL,
  fun = mean,
  na_rm = TRUE,
  ci_level = 0.95,
  ci_lower_bound = "value_range",
  ci_upper_bound = "value_range",
  boot = FALSE,
  repetitions = 1000,
  seed = NULL
)
```

## Arguments

- sim_result:

  A `sim_result` object returned by
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).

- group_by:

  Names of the columns that define the groups, as a character vector.
  Default `NULL`: one group per item and combination of `model` and
  every setting that was varied, i.e. the factors of your design and
  `system_prompt` where they have more than one value in the data
  (`temperature` only where it differs, e.g. between the runs of a
  combined result; `simulation_id` where the runs differ in other
  settings, such as the prompt). `"item"` stands for the column
  `item_id`, the position of an item in the `items` of the design (the
  item texts are in `result$metadata$call_args$items`). Examples:
  `"model"`, `c("model", "item")`, `c("model", "style", "item")`. `""`
  returns the data unchanged, one row per call.

- cols:

  Names of the columns to summarize, as a character vector, e.g.
  `"rating"`. Default `NULL` uses all numeric and yes/no (logical)
  fields of your `response_schema` (columns added by the package, factor
  columns and criterion columns from
  [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
  are skipped); for a yes/no field, the mean is the share of `TRUE`.
  Other columns are dropped with a warning.

- fun:

  The summary to compute per group. Default `mean`. Give a function that
  takes the group's values, e.g. `median`, `sd` or
  `function(x) mean(x > 3)`. A formula using `x` for the values works as
  well, e.g. `~ median(x)` or `~ quantile(x, c(0.25, 0.5, 0.75))`.
  Missing values are removed before `fun` is called (see `na_rm`), so
  `fun` does not need `na.rm = TRUE`. A formula can use the objects that
  exist where the formula was written.

- na_rm:

  Whether missing values (`NA`, e.g. from failed calls) are removed
  before `fun` is called, `TRUE` or `FALSE`. Default `TRUE`. With
  `FALSE`, `fun` gets the values with `NA`s and must handle them itself,
  e.g. `fun = function(x) sum(is.na(x))` to count them.

- ci_level:

  Confidence level of the interval, a number between `0` and `1`
  (exclusive). Default `0.95`. `NULL` skips SE and interval.

- ci_lower_bound, ci_upper_bound:

  Lowest and highest value the interval may reach. Three options:

  - `"value_range"` (default): the limits of the `value_range` of the
    run (see
    [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
    and
    [`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md)),
    for each column separately, with a message saying which limits are
    used. A mean or median of values between 1 and 9 lies between 1 and
    9 as well, so the interval is kept within the scale too. These
    limits are only used with `fun = mean` and `fun = median`; other
    summaries (e.g. a standard deviation or a share) can lie outside the
    value range, so their interval gets no limit. A column without a
    recorded range gets no limit either.

  - a number, e.g. `ci_lower_bound = 1` and `ci_upper_bound = 5` for a
    1-5 scale: the same limit for all columns.

  - `NULL`: no limit.

- boot:

  Whether SE and interval come from the bootstrap (`TRUE`) or the usual
  formula (`FALSE`, default). See Details.

- repetitions:

  Number of bootstrap resamples, a whole number of at least `2`. Only
  used with `boot = TRUE`. Default `1000`.

- seed:

  A whole number that fixes the bootstrap draws, so the same call gives
  the same interval again. The random number state of your R session is
  left unchanged. Only used with `boot = TRUE`. Default `NULL`
  (different draws each time).

## Value

With `group_by = ""`: the result data, one row per call. Otherwise a
data frame with one row per group: the `group_by` columns plus, for each
summarized column `col` (e.g. `rating`):

- `col_agg`: the result of `fun`, e.g. the mean rating;

- `col_se`: its standard error (by the formula for the mean unless
  `boot = TRUE`; see Details);

- `col_ci_lower`, `col_ci_upper`: the confidence interval;

- `col_n`: the number of non-missing values in the group.

If `fun` returns several values, the columns get a suffix per value: its
name (e.g. `rating_agg.25` for the 25 percent quantile; characters other
than letters, digits, `.`, `_` and `-` are removed) or its position
(`.1`, `.2`, ...). `col_n` appears once. The attribute
`aggregate_metadata` records the settings used (grouping columns,
summarized columns, `fun`, `ci_level`, bootstrap settings).

## Details

**Grouping.** All calls with the same values in the `group_by` columns
form one group, and each group becomes one row. Everything not named in
`group_by` is pooled. With the default `group_by = NULL`, each item gets
one row per combination of model and varied settings, so only its
iterations are pooled. With `group_by = "item"`, the ratings of all
models, system prompts, factor levels and iterations are pooled per
item; with `group_by = c("model", "item")`, those of all settings except
the model.

**Standard error and confidence interval.** The standard error (SE)
describes how precisely the group mean is estimated from the calls you
made; it gets smaller with more calls. The confidence interval is a
range around the mean built so that, over many repeated studies, it
contains the true mean in a share of `ci_level` (e.g. 95 percent) of
them. By default both come from the formula for the mean. With `x` the
non-missing values of a column in a group and `n` their number:

- SE = `sd(x) / sqrt(n)`, the standard error of the mean of `x`;

- interval = `fun(x)` plus or minus `qt((1 + ci_level) / 2, n - 1)`
  times SE, i.e. the t interval of a mean, centered on the result of
  `fun`.

Both always describe the variability of the mean, whatever `fun` is. For
`fun = mean` they are the usual standard error and t interval. For any
other `fun` (median, a share such as `~ mean(x > 5)`, a standard
deviation, quantiles, ...) the precision of that statistic differs from
that of the mean (for a share of yes/no answers, for example, the
correct SE is `sqrt(p * (1 - p) / n)`, not the SE of the ratings), so
the formula values are not its SE and interval, and a warning says so.
Use `boot = TRUE` to get an SE and interval of the statistic itself.

**Bootstrap.** With `boot = TRUE`, the values of a group are resampled
with replacement `repetitions` times and `fun` is applied to each
resample. SE is the standard deviation of these results, and the
interval runs from their lower to their upper percentile (e.g. 2.5th and
97.5th for `ci_level = 0.95`). With `na_rm = TRUE`, missing values
(failed calls) are left out before resampling, so every resample has as
many values as the group has valid ones. Use `seed` to get the same
interval each time.

**Groups with fewer than two values** get `NA` for SE and interval.

**Summaries that return several values.** If `fun` returns more than one
value per group, e.g. `~ quantile(x, c(0.25, 0.75))`, each value gets
its own set of columns (see Value).

**Combined results.** When grouping by item in a result from
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
or
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md),
all runs must have used the same items in the same order, because
`item_id` (the position of an item in the item list) is treated as the
same item in every run. Otherwise the function stops with an error.

## See also

[`summary.sim_result()`](https://tima97.github.io/llmsim/reference/summary.sim_result.md)
for a quick printed overview of a run (failures, statistics per model
and factor); `aggregate_simulation()` returns a table of values per
group for further analysis.

## Examples

``` r
# Mean rating per model, level of `example` and item
head(aggregate_simulation(example_sim))
#> aggregate_simulation(): confidence intervals are kept within the value range of the run (rating: 1 to 9). Set ci_lower_bound and ci_upper_bound to other numbers, or to NULL for no limit.
#>       model    example item_id rating_n rating_agg rating_se rating_ci_lower
#> 1 gemma3:4b no_example       1       20       2.15 0.0819178        1.978544
#> 2 gemma3:4b no_example       2       20       3.00 0.0000000        3.000000
#> 3 gemma3:4b no_example       3       20       7.00 0.0000000        7.000000
#> 4 gemma3:4b no_example       4       20       3.00 0.0000000        3.000000
#> 5 gemma3:4b no_example       5       20       6.00 0.0000000        6.000000
#> 6 gemma3:4b no_example       6       20       3.00 0.0000000        3.000000
#>   rating_ci_upper
#> 1        2.321456
#> 2        3.000000
#> 3        7.000000
#> 4        3.000000
#> 5        6.000000
#> 6        3.000000

# Mean rating per item, pooled over models and levels of `example`
head(aggregate_simulation(example_sim, group_by = "item"))
#> aggregate_simulation(): confidence intervals are kept within the value range of the run (rating: 1 to 9). Set ci_lower_bound and ci_upper_bound to other numbers, or to NULL for no limit.
#>   item_id rating_n rating_agg  rating_se rating_ci_lower rating_ci_upper
#> 1       1      240   2.070833 0.07009107        1.932758        2.208909
#> 2       2      240   4.062500 0.10480627        3.856038        4.268962
#> 3       3      240   6.700000 0.04581510        6.609747        6.790253
#> 4       4      239   5.523013 0.09502437        5.335816        5.710209
#> 5       5      240   5.625000 0.07401727        5.479190        5.770810
#> 6       6      240   4.133333 0.06571850        4.003872        4.262795

# Mean rating per model; the CI stays within the value range of the
# run (1 to 9). NULL removes the limits.
aggregate_simulation(example_sim, group_by = "model")
#> aggregate_simulation(): confidence intervals are kept within the value range of the run (rating: 1 to 9). Set ci_lower_bound and ci_upper_bound to other numbers, or to NULL for no limit.
#>         model rating_n rating_agg  rating_se rating_ci_lower rating_ci_upper
#> 1   gemma3:4b     1600   4.588750 0.05226049        4.486244        4.691256
#> 2  gemma3:12b     1600   4.849375 0.04901588        4.753233        4.945517
#> 3 llama3.1:8b     1597   5.608641 0.04692512        5.516600        5.700683
aggregate_simulation(example_sim, group_by = "model",
                     ci_lower_bound = NULL, ci_upper_bound = NULL)
#>         model rating_n rating_agg  rating_se rating_ci_lower rating_ci_upper
#> 1   gemma3:4b     1600   4.588750 0.05226049        4.486244        4.691256
#> 2  gemma3:12b     1600   4.849375 0.04901588        4.753233        4.945517
#> 3 llama3.1:8b     1597   5.608641 0.04692512        5.516600        5.700683

# Share of ratings above 5, as a one-sided formula (data is x; NAs are
# removed before the call), with SE and CI from the bootstrap
aggregate_simulation(example_sim, group_by = "model", fun = ~ mean(x > 5),
                     boot = TRUE, repetitions = 200)
#>         model rating_n rating_agg  rating_se rating_ci_lower rating_ci_upper
#> 1   gemma3:4b     1600  0.4843750 0.01259382       0.4543594       0.5037656
#> 2  gemma3:12b     1600  0.4706250 0.01216933       0.4437187       0.4919219
#> 3 llama3.1:8b     1597  0.5416406 0.01198529       0.5196306       0.5624296
```
