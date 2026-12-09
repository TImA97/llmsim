# Simulate average ratings for smaller numbers of iterations

This function answers what the average rating of each item would have
been if you had asked the model only 1, 5 or 10 times instead of all
iterations. It does so by resampling: it repeatedly draws a number of
ratings at random from the ratings you collected and averages them.

Most users do not need to call it directly.
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
and
[`plot_boot_correlations()`](https://tima97.github.io/llmsim/reference/plot_boot_correlations.md)
use it to show how agreement with the criterion grows with the number of
iterations. Call `boot_means()` yourself to inspect the simulated
averages, or to compute them once and pass them to
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
via `boot_means_result`.

## Usage

``` r
boot_means(
  sim_result,
  llm_col,
  group_by = NULL,
  n_iter = NULL,
  repetitions = 100,
  seed = NULL
)
```

## Arguments

- sim_result:

  A `sim_result` object returned by
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  (criterion columns are not needed).

- llm_col:

  Name of the column that holds the model's ratings, as a string. This
  is a field of your `response_schema`, e.g. `"rating"`.

- group_by:

  Names of columns whose values are resampled separately, as a character
  vector. Default `NULL`: `model` plus every setting that was varied,
  i.e. the factors of your design and `system_prompt` where they have
  more than one value in the data (`temperature` only where it differs,
  e.g. between the runs of a combined result; `simulation_id` where the
  runs differ in other settings, such as the prompt). Conditions (see
  Details) are always resampled separately, so this matters only for
  further columns, e.g. a column you added yourself. `"item"` stands for
  the column `item_id`.

- n_iter:

  The numbers of iterations to simulate, as a vector of whole numbers.
  For example, `n_iter = c(1, 10)` simulates studies that asked the
  model once and ten times per item. Default `NULL`: the steps 1, 2, 5,
  10, 20, 50, 100, ... up to the number of iterations you collected per
  item, plus that number itself (e.g. 1, 2, 5, 10, 20 for a run with 20
  iterations).

- repetitions:

  How often the random drawing is repeated for each `n_iter` value, a
  whole number. Default `100`. More repetitions give more stable results
  but take longer.

- seed:

  A whole number that fixes the random draws, so the same call gives the
  same result again. The random number state of your R session is left
  unchanged. Default `NULL` (different draws each time).

## Value

A data frame with one row per condition, `n_iter` value, repetition and
item, and these columns:

- the columns that define a condition: `model`, `system_prompt`,
  `temperature`, one column per factor of the design, any further
  `group_by` columns, and `simulation_id` when the runs of a combined
  result are resampled separately (see Details);

- `n_iter`: the number of ratings drawn;

- `repetition`: the number of the repetition (`1` to `repetitions`);

- `item_id`: the item;

- `boot_mean`: the mean of the drawn ratings.

## Details

**Resampling.** For each value in `n_iter` and each item, `n_iter`
ratings are drawn at random from that item's ratings, with replacement
(the same rating can be drawn more than once). Their mean is one
simulated average. This is repeated `repetitions` times. This technique
is called the bootstrap. Because draws are with replacement, even
`n_iter` equal to the number of iterations gives slightly different
values than the plain mean of all ratings.

**Which ratings are drawn together.** The ratings of an item are drawn
only from the ratings this item received in one condition. A condition
is one combination of model, system prompt and the levels of the
design's factors (e.g. `example`), and of temperature where it differs
between the runs of a combined result. So ratings of different items,
and ratings from different conditions, are never mixed. In particular,
an item's mean always comes from the ratings of one model; to average
over models, leave `model` out of `group_by` in
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md),
which then averages the correlations of the models. Columns you name in
`group_by` are resampled separately in the same way, even if they are
not part of the design (e.g. a column you added yourself).

**What the output contains.** `boot_means()` does not average over
models or other conditions: each row of its output is the simulated mean
of one item in one condition, for one `n_iter` value and one repetition.
To show which condition a row belongs to, the output always has the
columns `model`, `system_prompt`, `temperature` and one column per
factor of the design, plus any further `group_by` columns. Averaging
over conditions happens only afterwards, in
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md):
its output has just the columns named in its `group_by`, e.g. no `model`
column with `group_by = "example"`.

**Combined results.** Runs that differ only in their iterations (same
prompt, items, response schema, provider, server and model settings) are
one pool: e.g. a run with 20 iterations extended by 20 more allows
`n_iter` up to 40. Runs that differ in anything else are resampled
separately, like different conditions, and the output then has a
`simulation_id` column. To resample the runs separately in any case, add
`"simulation_id"` to `group_by`.

**Missing ratings.** Failed calls (rating `NA`) are left out before
drawing, so each item is resampled from its valid ratings only.

**Too large `n_iter` values.** Values of `n_iter` larger than the number
of iterations collected per item are dropped with a warning, because
drawing more ratings than were collected only repeats them. If no value
is left, the function stops with an error. The default (`n_iter = NULL`)
only uses values that fit. This is checked per condition: in a combined
result where one model has 5 iterations and another 20, the values above
5 are dropped for the first model only (with a warning if you set
`n_iter` yourself, with a message for the default), so its curve in
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
ends at 5.

**Combined results.** In a result built with
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
or
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md),
`item_id` (the position of an item in the item list) is treated as the
same item in every run. All runs must therefore have used the same items
in the same order; otherwise the function stops with an error. Adding
iterations with
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
keeps the items, so it is not affected. Runs with different items have
to be analyzed one at a time. Unlike
[`aggregate_simulation()`](https://tima97.github.io/llmsim/reference/aggregate_simulation.md),
this check always runs, because resampling always happens per item.

## Examples

``` r
# Simulated item means for 1, 5 and 20 ratings per item
means <- boot_means(example_sim, llm_col = "rating",
                    n_iter = c(1, 5, 20), repetitions = 10)
head(means)
#>       model    example system_prompt temperature n_iter repetition item_id
#> 1 gemma3:4b no_example                         1      1          1       1
#> 2 gemma3:4b no_example                         1      1          1       2
#> 3 gemma3:4b no_example                         1      1          1       3
#> 4 gemma3:4b no_example                         1      1          1       4
#> 5 gemma3:4b no_example                         1      1          1       5
#> 6 gemma3:4b no_example                         1      1          1       6
#>   boot_mean
#> 1         3
#> 2         3
#> 3         7
#> 4         3
#> 5         6
#> 6         3
```
