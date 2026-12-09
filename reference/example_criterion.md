# Example criterion values for the example result

Made-up criterion values for the 20 items of
[example_sim](https://tima97.github.io/llmsim/reference/example_sim.md),
on the same 1-9 scale. Use them to try
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
and the functions that compare model answers with a criterion.

**These values are invented for demonstration.** They are not human
ratings or published norms and must not be used for research.

## Usage

``` r
example_criterion
```

## Format

A data frame with 20 rows and 2 columns:

- `item_text`:

  The item, as in `example_sim$metadata$call_args$items`.

- `gold_rating`:

  The criterion value (number between 1 and 9).

## Source

Written by the package authors; see `data-raw/example_llm_sim_data.R` in
the package repository.

## See also

[example_sim](https://tima97.github.io/llmsim/reference/example_sim.md)
for the simulation result.

## Examples

``` r
head(example_criterion)
#>                    item_text gold_rating
#> 1            hit rock bottom         1.5
#> 2            bite the bullet         3.5
#> 3              break the ice         7.0
#> 4            spill the beans         5.0
#> 5 let the cat out of the bag         4.5
#> 6               on the fence         4.5

joined <- join_criterion(example_sim, example_criterion,
                         key_col = "item_text", add_cols = "gold_rating")
evaluate_correlations(joined, llm_col = "rating",
                     criterion_col = "gold_rating", group_by = "model")
#>         model correlation          se  ci_lower  ci_upper avg_ci_lower
#> 1   gemma3:4b   0.8865903 0.002752683 0.8811113 0.8920694    0.7317318
#> 2  gemma3:12b   0.8904707 0.003470698 0.8835624 0.8973789    0.7407572
#> 3 llama3.1:8b   0.7407624 0.012161006 0.7165565 0.7649683    0.4559624
#>   avg_ci_upper  n
#> 1    0.9545129 20
#> 2    0.9560736 20
#> 3    0.8893561 20
```
