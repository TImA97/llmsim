# Correlation with the criterion for different numbers of iterations

This function answers how many times you need to ask a model about each
item before its average rating agrees well with the criterion. Asking
several times and averaging smooths out random variation in the answers,
so the correlation with the criterion usually rises with the number of
iterations and then levels off. This function shows that curve.

For each number of iterations in `n_iter`, it simulates studies that
asked the model that many times per item (see
[`boot_means()`](https://tima97.github.io/llmsim/reference/boot_means.md)),
correlates the simulated average ratings with the criterion, and reports
the typical correlation and how much it varies. Use it to decide how
many iterations a study needs.
[`plot_boot_correlations()`](https://tima97.github.io/llmsim/reference/plot_boot_correlations.md)
draws the result.

Run
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
first, so that the result contains the criterion values (a reference
value for each item, e.g. human ratings or known true values).

## Usage

``` r
boot_correlations(
  sim_result,
  llm_col = NULL,
  criterion_col,
  group_by = NULL,
  n_iter = NULL,
  repetitions = NULL,
  ci_level = 0.95,
  seed = NULL,
  boot_means_result = NULL,
  min_n = 3
)
```

## Arguments

- sim_result:

  A `sim_result` object returned by
  [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md),
  i.e. a simulation result with criterion columns added.

- llm_col:

  Name of the column that holds the model's ratings, as a string, e.g.
  `"rating"`. Needed unless you supply `boot_means_result`.

- criterion_col:

  Name of the criterion column to compare with, as a string, e.g.
  `"gold_rating"`.

- group_by:

  Names of the columns to report results for, as a character vector. You
  get one curve per combination of their values. Default `NULL`: `model`
  plus every setting that was varied, i.e. the factors of your design
  and `system_prompt` where they have more than one value in the data
  (`temperature` only where it differs, e.g. between the runs of a
  combined result; `simulation_id` where the runs differ in other
  settings, such as the prompt). Give e.g. `"model"` to average the
  correlations over all other settings (see Details). `"item"` (the
  column `item_id`) is accepted but not useful here, because each
  correlation is computed across the items.

- n_iter:

  The numbers of iterations to simulate, as a vector of whole numbers,
  e.g. `c(1, 5, 10, 25)`. Default `NULL`: the steps 1, 2, 5, 10, 20, 50,
  100, ... up to the number of iterations you collected per item, plus
  that number itself. Values you set yourself that are too large are
  skipped with a warning.

- repetitions:

  How often the random drawing is repeated for each `n_iter` value, a
  whole number. Default `NULL`, which means `100`.

- ci_level:

  Confidence level of `ci_lower`/`ci_upper` and share of the
  per-repetition correlations covered by `boot_ci_lower` to
  `boot_ci_upper`, a number between `0` and `1`. Default `0.95`.

- seed:

  A whole number that fixes the random draws, so the same call gives the
  same result again. The random number state of your R session is left
  unchanged. Default `NULL` (different draws each time).

- boot_means_result:

  Optional output of
  [`boot_means()`](https://tima97.github.io/llmsim/reference/boot_means.md)
  to reuse instead of resampling again. Default `NULL` (resample here).

- min_n:

  Smallest number of items needed to compute a correlation, a whole
  number of at least 3 (with two items, every correlation is -1 or 1).
  Repetitions with fewer items (e.g. because of missing ratings or
  criterion values) give no correlation and are left out of the
  averages. Default `3`.

## Value

A data frame with one row per `group_by` combination and `n_iter` value,
and these columns:

- the `group_by` columns;

- `n_iter`: the number of iterations per item;

- `correlation`: mean correlation with the criterion over the
  repetitions;

- `se`: precision of `correlation` from the bootstrap (gets smaller with
  more `repetitions`; see Details);

- `ci_lower`, `ci_upper`: `correlation` plus or minus a normal quantile
  times `se` (precision of the bootstrap, see Details);

- `boot_ci_lower`, `boot_ci_upper`: percentile bootstrap interval: how
  much `correlation` could vary between studies with `n_iter` iterations
  per item;

- `n`: number of items used for the correlations.

The names are those of
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md),
but `se` and `ci_lower`/`ci_upper` mean something different there (see
Details).

## Details

**How the values are computed.** For each `n_iter` value, the simulated
item means of one repetition are correlated with the criterion across
items (Pearson correlation). This happens separately for every
condition: one combination of model, system prompt and factor levels,
and of temperature where it differs between the runs of a combined
result (not including the item, because the correlation is computed
across items). Runs of a combined result that differ only in their
iterations are one pool (see
[`boot_means()`](https://tima97.github.io/llmsim/reference/boot_means.md));
other runs are separate conditions. Within each repetition, the
correlations of the conditions in a `group_by` combination are averaged
(each condition counts equally). This gives one correlation per
repetition and `group_by` combination. With the default
`group_by = NULL`, each combination of model and varied settings is its
own group, so nothing is averaged; with `group_by = "model"` and four
levels of a factor, it is the average of the model's four correlations.
These values are then summarized over the repetitions:

- `correlation` is their mean.

- `boot_ci_lower` and `boot_ci_upper` are their middle `ci_level` share
  (e.g. their 2.5th and 97.5th percentile for `ci_level = 0.95`): a
  percentile bootstrap interval. It shows how much the value in
  `correlation` could vary from one study with `n_iter` iterations per
  item to the next. When `group_by` pools several conditions, that value
  is an average over conditions: the interval then refers to a study
  that covers all these conditions with `n_iter` iterations each and
  reports the average of their correlations. Such an average varies less
  than the correlation of a single condition, so the interval is
  narrower than for each condition alone; with the default
  `group_by = NULL`, you get the interval per condition. Only the
  model's answers are resampled; the items stay the same, so the
  interval reflects the randomness of the answers, not the choice of
  items. It does not get narrower with more `repetitions`.

- `se`, `ci_lower` and `ci_upper` describe how precisely the bootstrap
  has determined `correlation`: `se` is the standard deviation of the
  per-repetition values divided by the square root of `repetitions`, and
  `ci_lower`/`ci_upper` are `correlation` plus or minus a t quantile
  (`repetitions` minus one degrees of freedom) times `se`, kept between
  `-1` and `1`. They get smaller with more `repetitions` and are not the
  uncertainty of a study; use them only to check that `repetitions` is
  large enough for a smooth curve.

**Compared with
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md).**
The column names are the same, but `se` and `ci_lower`/`ci_upper` mean
something different: there they come from the variation between the
iterations of the simulation, i.e. the uncertainty of the mean
correlation of single iterations. Here they come from the variation
between bootstrap repetitions. Conditions are also combined differently:
when `group_by` pools several conditions,
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)
pools all single correlations (e.g. 4 conditions x 20 iterations = 80
values), while this function first averages the conditions within each
repetition (e.g. 4 correlations into 1) and then summarizes the
repetitions (e.g. 100 values). `correlation` is the same either way when
every condition has the same number of iterations; otherwise
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)
gives a condition with more iterations more weight, while here each
condition counts equally.

A correlation needs at least `min_n` items (default 3) with both a
simulated mean and a criterion value; with fewer, it is `NA` and left
out of the averages.

**Reusing resampled values.** Resampling can take a while. You can run
[`boot_means()`](https://tima97.github.io/llmsim/reference/boot_means.md)
once and pass its output as `boot_means_result`. `n_iter` and
`repetitions` are then taken from `boot_means_result`; `n_iter`,
`repetitions` and `seed` given here are ignored, with a warning, and
`llm_col` is not needed. Conditions that are in the result but missing
from `boot_means_result`, and conditions of `boot_means_result` without
criterion values in the result (e.g. because the result was filtered
afterwards), are left out with a warning.

**Combined results.** All runs must have used the same items in the same
order; see
[`boot_means()`](https://tima97.github.io/llmsim/reference/boot_means.md).

## Examples

``` r
joined <- join_criterion(example_sim, example_criterion,
                         key_col = "item_text", add_cols = "gold_rating")

# Correlation with the criterion when averaging 1, 5 or 20 ratings per item
boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                  n_iter = c(1, 5, 20), repetitions = 20)
#>          model      example n_iter correlation           se  ci_lower  ci_upper
#> 1    gemma3:4b   no_example      1   0.8946328 0.0019763456 0.8904962 0.8987693
#> 2    gemma3:4b   no_example      5   0.8990723 0.0006598294 0.8976913 0.9004534
#> 3    gemma3:4b   no_example     20   0.8998070 0.0004446138 0.8988764 0.9007376
#> 4    gemma3:4b lower_anchor      1   0.8578746 0.0028860394 0.8518340 0.8639151
#> 5    gemma3:4b lower_anchor      5   0.8685115 0.0010989094 0.8662115 0.8708115
#> 6    gemma3:4b lower_anchor     20   0.8700210 0.0005038320 0.8689664 0.8710755
#> 7    gemma3:4b upper_anchor      1   0.9220289 0.0032055028 0.9153197 0.9287381
#> 8    gemma3:4b upper_anchor      5   0.9260195 0.0011688360 0.9235731 0.9284659
#> 9    gemma3:4b upper_anchor     20   0.9241247 0.0006083903 0.9228513 0.9253981
#> 10   gemma3:4b both_anchors      1   0.8762110 0.0031790740 0.8695571 0.8828649
#> 11   gemma3:4b both_anchors      5   0.8813049 0.0014106824 0.8783523 0.8842575
#> 12   gemma3:4b both_anchors     20   0.8835332 0.0005442186 0.8823942 0.8846723
#> 13  gemma3:12b   no_example      1   0.8531574 0.0034460097 0.8459449 0.8603700
#> 14  gemma3:12b   no_example      5   0.8647977 0.0014536633 0.8617551 0.8678402
#> 15  gemma3:12b   no_example     20   0.8705556 0.0006588567 0.8691766 0.8719346
#> 16  gemma3:12b lower_anchor      1   0.8968654 0.0052941258 0.8857847 0.9079461
#> 17  gemma3:12b lower_anchor      5   0.9082269 0.0020231734 0.9039923 0.9124614
#> 18  gemma3:12b lower_anchor     20   0.9089937 0.0009755332 0.9069519 0.9110355
#> 19  gemma3:12b upper_anchor      1   0.9186161 0.0020998118 0.9142211 0.9230111
#> 20  gemma3:12b upper_anchor      5   0.9245933 0.0011296163 0.9222290 0.9269576
#> 21  gemma3:12b upper_anchor     20   0.9264341 0.0004231093 0.9255485 0.9273197
#> 22  gemma3:12b both_anchors      1   0.8896141 0.0051409919 0.8788539 0.9003744
#> 23  gemma3:12b both_anchors      5   0.9115204 0.0021257868 0.9070710 0.9159697
#> 24  gemma3:12b both_anchors     20   0.9179820 0.0011180467 0.9156419 0.9203221
#> 25 llama3.1:8b   no_example      1   0.7361329 0.0223551397 0.6893430 0.7829227
#> 26 llama3.1:8b   no_example      5   0.8618712 0.0063262338 0.8486303 0.8751122
#> 27 llama3.1:8b   no_example     20   0.8935643 0.0051514223 0.8827822 0.9043463
#> 28 llama3.1:8b lower_anchor      1   0.6872163 0.0217858241 0.6416181 0.7328146
#> 29 llama3.1:8b lower_anchor      5   0.8657790 0.0080685354 0.8488914 0.8826667
#> 30 llama3.1:8b lower_anchor     20   0.9056397 0.0048939147 0.8953966 0.9158828
#> 31 llama3.1:8b upper_anchor      1   0.7966130 0.0152492804 0.7646959 0.8285301
#> 32 llama3.1:8b upper_anchor      5   0.8967066 0.0052039753 0.8858146 0.9075987
#> 33 llama3.1:8b upper_anchor     20   0.9287525 0.0023637452 0.9238051 0.9336999
#> 34 llama3.1:8b both_anchors      1   0.6822467 0.0170728983 0.6465127 0.7179807
#> 35 llama3.1:8b both_anchors      5   0.8511466 0.0093649325 0.8315455 0.8707476
#> 36 llama3.1:8b both_anchors     20   0.8965752 0.0046733381 0.8867938 0.9063566
#>    boot_ci_lower boot_ci_upper  n
#> 1      0.8749266     0.9060050 20
#> 2      0.8942661     0.9040415 20
#> 3      0.8953307     0.9018694 20
#> 4      0.8375649     0.8784438 20
#> 5      0.8603321     0.8772725 20
#> 6      0.8677006     0.8750362 20
#> 7      0.8872508     0.9370966 20
#> 8      0.9158141     0.9337697 20
#> 9      0.9194090     0.9291671 20
#> 10     0.8529143     0.8956117 20
#> 11     0.8701135     0.8930058 20
#> 12     0.8782531     0.8871043 20
#> 13     0.8277837     0.8812912 20
#> 14     0.8552902     0.8765030 20
#> 15     0.8650088     0.8751909 20
#> 16     0.8455841     0.9223733 20
#> 17     0.8903406     0.9218942 20
#> 18     0.9007182     0.9149352 20
#> 19     0.9015670     0.9325549 20
#> 20     0.9159538     0.9335694 20
#> 21     0.9230656     0.9291058 20
#> 22     0.8519742     0.9256322 20
#> 23     0.8946386     0.9256301 20
#> 24     0.9092443     0.9269725 20
#> 25     0.5173058     0.8640725 20
#> 26     0.8176329     0.9165269 20
#> 27     0.8472781     0.9242015 20
#> 28     0.4882920     0.8078981 20
#> 29     0.7997573     0.9236647 20
#> 30     0.8632612     0.9378613 20
#> 31     0.6706290     0.8929730 20
#> 32     0.8518726     0.9323421 20
#> 33     0.9083339     0.9448069 20
#> 34     0.5252271     0.7677315 20
#> 35     0.7670960     0.9143518 20
#> 36     0.8604048     0.9291827 20
```
