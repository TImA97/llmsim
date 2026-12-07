# Add criterion values to simulation results

To judge a model's ratings, you need something to compare them with: the
criterion. These are reference values for the same items, for example
published human norms or values known to be true. This function adds the
criterion to the simulation result, so that each model call is next to
the criterion value of its item.

This is the first step of every comparison.
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md),
[`evaluate_errors()`](https://tima97.github.io/llmsim/reference/evaluate_errors.md),
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
and the plotting functions expect a result that went through
`join_criterion()`.

## Usage

``` r
join_criterion(
  sim_result,
  criterion,
  key_col,
  add_cols = NULL,
  drop_unmatched = TRUE,
  by = "item_text",
  items = NULL
)
```

## Arguments

- sim_result:

  A `sim_result` object returned by
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md),
  or a combined result from
  [`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
  or
  [`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md).

- criterion:

  A data frame with one row per item and the criterion values, e.g. a
  table of human norms or of true values. It needs a column that
  identifies the item (see `key_col`).

- key_col:

  Name of the column in `criterion` that identifies the item, as a
  string. With `by = "item_text"` (the default) it holds the item texts,
  e.g. `key_col = "word"`; with `by = "item_id"` it holds the item
  numbers.

- add_cols:

  Names of the `criterion` columns to add, as a character vector, e.g.
  `c("gold_rating")`. Default `NULL` adds all columns except `key_col`.
  Use it to leave out columns you do not need.

- drop_unmatched:

  What to do with calls whose item has no row in `criterion`. `TRUE`
  (default) removes them. `FALSE` keeps them and fills the criterion
  columns with `NA`.

- by:

  How items are matched, as a string:

  - `"item_text"` (default): by the item text. The result must still
    contain the item texts, or you supply them via `items`.

  - `"item_id"`: by the item's position in the item list (`1`, `2`,
    ...). `key_col` must then hold these whole numbers.

- items:

  The item texts, as a character vector in the order given to
  [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md).
  Only needed with `by = "item_text"` when the result no longer contains
  them. They replace the stored items; in a combined result they are
  used for every run. Default `NULL` (use the stored items).

## Value

The `sim_result` with the criterion columns added to its data. Calls are
dropped or kept as set by `drop_unmatched`. The names of the added
columns are stored in `metadata$criterion_cols`; other functions use
this list to tell criterion columns from model output. Renamed columns
(see Details) are listed in `metadata$criterion_col_renames`.

## Details

**Matching items.** By default, items are matched by their text: the
`key_col` column of `criterion` must contain exactly the item texts you
gave to
[`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md).
Each item may appear only once in `criterion`; if a key appears more
than once, the function stops with an error. If you have several
criterion values per item (e.g. ratings of several people), average them
first.

**Matching by number.** With `by = "item_id"`, items are matched by
their position in the item list instead (`1` for the first item, `2` for
the second, ...). Use this if the item texts were removed from the
result (`strip_items = TRUE` in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md),
or
[`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md))
and you do not want to supply them again via `items`.

**Combined results.** In a result built with
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
or
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md),
each row is matched using the items of its own run, so with
`by = "item_text"` the runs may use different items. With
`by = "item_id"`, item numbers are only comparable when all runs used
the same items in the same order; otherwise the function stops.

**Several criteria.** `join_criterion()` can be called again to add
further criterion columns; the columns of earlier calls stay criterion
columns.

**Items without a match.** Items of the result that have no row in
`criterion` give a warning naming them; their calls are removed or kept
with `NA` criterion values, as set by `drop_unmatched`. Rows of
`criterion` without an item in the result only give a message, since a
criterion table often covers more items than a study uses. Entries that
differ only in upper/lower case or in leading or trailing spaces are
pointed out, as they are a common reason for missing matches.

**Name clashes.** A criterion column whose name already exists in the
result (other than `key_col`) gets the suffix `".criterion"`, e.g.
`model` becomes `model.criterion`.

## Examples

``` r
# The criterion has one row per item, identified by its text
head(example_criterion)
#>                    item_text gold_rating
#> 1            hit rock bottom         1.5
#> 2            bite the bullet         3.5
#> 3              break the ice         7.0
#> 4            spill the beans         5.0
#> 5 let the cat out of the bag         4.5
#> 6               on the fence         4.5
joined <- join_criterion(example_sim, example_criterion, key_col = "item_text")
head(joined$data[, c("item_id", "model", "rating", "gold_rating")])
#>   item_id     model rating gold_rating
#> 1       1 gemma3:4b      2         1.5
#> 2       1 gemma3:4b      2         1.5
#> 3       1 gemma3:4b      2         1.5
#> 4       1 gemma3:4b      2         1.5
#> 5       1 gemma3:4b      2         1.5
#> 6       1 gemma3:4b      2         1.5

# Join on the integer item_id index instead of the item text. This works
# even when the result's items have been removed (strip_items / remove_items).
crit_id <- data.frame(item_id = 1:20,
                      gold_rating = example_criterion$gold_rating)
joined_id <- join_criterion(remove_items(example_sim), crit_id,
                            key_col = "item_id", by = "item_id")
```
