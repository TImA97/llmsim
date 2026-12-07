# Combine several results into one

Puts the results of two or more runs into a single result, so you can
analyze them together. Use this when you ran a study in several parts,
e.g. one run per model, or a second run with more items, and want one
table of all answers.

## Usage

``` r
combine_simulations(..., force_join = FALSE, names = NULL)
```

## Arguments

- ...:

  The results to combine: either separate `sim_result` objects, e.g.
  `combine_simulations(a, b)`, or one list of them, e.g.
  `combine_simulations(list(a, b))`. At least two are needed. Names
  given here, e.g. `combine_simulations(pilot = a, main = b)`, are used
  as IDs like `names` (which takes precedence).

- force_join:

  `TRUE` or `FALSE`. If `FALSE` (default), results with different
  columns give an error. If `TRUE`, all columns are kept and missing
  values are filled with `NA`. The `simulation_id` column does not count
  here, so a combined result can be combined with a new result without
  `force_join = TRUE`.

  Different columns usually mean different response schemas or factors,
  i.e. runs that measured different things. With `force_join = TRUE`
  they are combined anyway, so check that the runs are comparable before
  analyzing them together, and group by `simulation_id` where they are
  not.

- names:

  Optional character vector of IDs for the runs, used as values of
  `simulation_id`, e.g. `c("pilot", "main")`. Give one name per input
  that has no `simulation_id` yet (i.e. that is not itself a combined
  result), in the order you pass the inputs. If `NULL` (default), the
  IDs are `"simulation_1"`, `"simulation_2"`, and so on; when some
  inputs are already combined, the numbering continues after their
  highest number.

## Value

A `sim_result` object containing the rows of all inputs, with a
`simulation_id` column, and the metadata of all runs.

## Details

The data tables are stacked on top of each other. A new column
`simulation_id` says which run each row came from, e.g. `"simulation_1"`
or a name you choose with `names`. The metadata of all runs is kept, one
entry per run.

**Results that are already combined.** You can combine a combined result
again, e.g. `combine_simulations(combined, res3)`. Rows that already
have a `simulation_id` keep it; only the new runs get one. If two inputs
use the same automatic ID (e.g. both contain `"simulation_1"`), the
later input's IDs are renumbered so that every run keeps a distinct ID.
Two inputs with the same custom ID give an error.

**Different columns.** Runs with different response schemas or factors
have different columns. By default this is an error, so that you do not
mix unrelated studies by accident. With `force_join = TRUE` all columns
are kept and missing values are filled with `NA`.

**Metadata of a combined result.** Most metadata entries become lists
with one entry per run, in the order of the runs: e.g.
`metadata$call_args[[2]]` holds the settings of the second run and
`metadata$simulation_ids[[2]]` its `simulation_id`. The seeds of all
runs are joined into one vector.

**Server versions.** If the same model ran on different server versions
or with different model files in the runs (for providers that report
these, such as Ollama), you get a warning: differences between the runs
may then come from the software rather than the design.

**Shortened factor levels.** Long factor levels are stored as short
labels such as `"style_1"` (see `max_text_length` in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).
Each run picks its own labels, so the same label could stand for
different texts in different runs. When combining, every level text gets
one label that is the same across all runs, and the data and
`metadata$factor_mappings` are updated to match.

## See also

[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md),
which runs a *new* simulation from the settings of an existing result
and then combines both; `combine_simulations()` itself only joins
results that already exist.

## Examples

``` r
# In practice these are separate runs, e.g. a run and its replication;
# here the example result is combined with itself
combined <- combine_simulations(example_sim, example_sim, names = c("run1", "run2"))
table(combined$data$simulation_id)   # rows per run
#> 
#> run1 run2 
#> 4800 4800 
```
