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
#> 1    gemma3:4b   no_example      1   0.8940629 0.0017679061 0.8903626 0.8977632
#> 2    gemma3:4b   no_example      5   0.8974614 0.0008813706 0.8956166 0.8993061
#> 3    gemma3:4b   no_example     20   0.8996068 0.0003889683 0.8987927 0.9004209
#> 4    gemma3:4b lower_anchor      1   0.9239568 0.0009064643 0.9220596 0.9258541
#> 5    gemma3:4b lower_anchor      5   0.9254682 0.0004300942 0.9245680 0.9263684
#> 6    gemma3:4b lower_anchor     20   0.9261114 0.0002912725 0.9255017 0.9267210
#> 7    gemma3:4b upper_anchor      1   0.8611973 0.0060376557 0.8485603 0.8738342
#> 8    gemma3:4b upper_anchor      5   0.8717170 0.0028392411 0.8657744 0.8776596
#> 9    gemma3:4b upper_anchor     20   0.8789211 0.0013886614 0.8760146 0.8818276
#> 10   gemma3:4b both_anchors      1   0.8848218 0.0034636003 0.8775724 0.8920712
#> 11   gemma3:4b both_anchors      5   0.8942010 0.0011786458 0.8917340 0.8966679
#> 12   gemma3:4b both_anchors     20   0.9004899 0.0009134179 0.8985781 0.9024017
#> 13  gemma3:12b   no_example      1   0.8498738 0.0024846961 0.8446732 0.8550743
#> 14  gemma3:12b   no_example      5   0.8651369 0.0017998309 0.8613698 0.8689040
#> 15  gemma3:12b   no_example     20   0.8704391 0.0008221336 0.8687183 0.8721598
#> 16  gemma3:12b lower_anchor      1   0.9293895 0.0029472940 0.9232207 0.9355583
#> 17  gemma3:12b lower_anchor      5   0.9362756 0.0014214830 0.9333004 0.9392508
#> 18  gemma3:12b lower_anchor     20   0.9379070 0.0007034124 0.9364347 0.9393793
#> 19  gemma3:12b upper_anchor      1   0.9042659 0.0042606634 0.8953483 0.9131836
#> 20  gemma3:12b upper_anchor      5   0.9175161 0.0017068108 0.9139437 0.9210885
#> 21  gemma3:12b upper_anchor     20   0.9168624 0.0007098818 0.9153766 0.9183482
#> 22  gemma3:12b both_anchors      1   0.9184993 0.0020488120 0.9142110 0.9227875
#> 23  gemma3:12b both_anchors      5   0.9236035 0.0011388072 0.9212199 0.9259870
#> 24  gemma3:12b both_anchors     20   0.9248742 0.0006004518 0.9236174 0.9261310
#> 25 llama3.1:8b   no_example      1   0.7737210 0.0185361962 0.7349243 0.8125177
#> 26 llama3.1:8b   no_example      5   0.8823184 0.0087492399 0.8640061 0.9006308
#> 27 llama3.1:8b   no_example     20   0.8960204 0.0041358924 0.8873639 0.9046769
#> 28 llama3.1:8b lower_anchor      1   0.7168706 0.0240637978 0.6665045 0.7672367
#> 29 llama3.1:8b lower_anchor      5   0.8661595 0.0162470893 0.8321539 0.9001650
#> 30 llama3.1:8b lower_anchor     20   0.9032806 0.0054330625 0.8919090 0.9146521
#> 31 llama3.1:8b upper_anchor      1   0.7253626 0.0192859268 0.6849967 0.7657285
#> 32 llama3.1:8b upper_anchor      5   0.8553601 0.0066583976 0.8414239 0.8692962
#> 33 llama3.1:8b upper_anchor     20   0.8822768 0.0047663009 0.8723008 0.8922528
#> 34 llama3.1:8b both_anchors      1   0.6679233 0.0240152448 0.6176589 0.7181878
#> 35 llama3.1:8b both_anchors      5   0.8238430 0.0100620907 0.8027828 0.8449032
#> 36 llama3.1:8b both_anchors     20   0.8653046 0.0045862407 0.8557054 0.8749037
#>    boot_ci_lower boot_ci_upper  n
#> 1      0.8759901     0.9030856 20
#> 2      0.8902915     0.9047201 20
#> 3      0.8967899     0.9023434 20
#> 4      0.9190941     0.9321114 20
#> 5      0.9230731     0.9297037 20
#> 6      0.9235340     0.9281266 20
#> 7      0.8017272     0.9023746 20
#> 8      0.8521083     0.8926971 20
#> 9      0.8697834     0.8886523 20
#> 10     0.8643503     0.9161885 20
#> 11     0.8868077     0.9025313 20
#> 12     0.8937267     0.9075382 20
#> 13     0.8298892     0.8652888 20
#> 14     0.8460812     0.8738050 20
#> 15     0.8631966     0.8762886 20
#> 16     0.9059716     0.9465646 20
#> 17     0.9240065     0.9488491 20
#> 18     0.9330721     0.9440951 20
#> 19     0.8817812     0.9390612 20
#> 20     0.9051621     0.9319816 20
#> 21     0.9119309     0.9222458 20
#> 22     0.8996105     0.9332586 20
#> 23     0.9169728     0.9342786 20
#> 24     0.9199438     0.9293941 20
#> 25     0.6279309     0.8893589 20
#> 26     0.8078997     0.9360913 20
#> 27     0.8662102     0.9193961 20
#> 28     0.5206558     0.8426305 20
#> 29     0.7052586     0.9458837 20
#> 30     0.8503635     0.9410012 20
#> 31     0.5749945     0.8590081 20
#> 32     0.8154007     0.9117867 20
#> 33     0.8342423     0.9142152 20
#> 34     0.4042292     0.7834186 20
#> 35     0.7411737     0.8941329 20
#> 36     0.8278583     0.8976879 20
```
