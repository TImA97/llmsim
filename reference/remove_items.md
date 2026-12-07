# Remove the item texts from a result

A result stores a copy of your items (the texts the models rated). This
function removes that copy, so the items cannot be read from the result,
from an `.rds` file you save it to, or from a
[`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md)
archive. This is called "stripping" or "redacting" the items.

## Usage

``` r
remove_items(sim_result)
```

## Arguments

- sim_result:

  A result from
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  (a `sim_result` object), including combined or extended results.

## Value

A copy of `sim_result` without the item texts. The object you pass in is
not changed, so assign the return value (`res <- remove_items(res)`).

## Details

Use this when the items are confidential or copyrighted and you want to
share or save the result without them. If you know this before a run,
you can instead set `strip_items = TRUE` in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).
Use `remove_items()` for a result you already have, e.g. after
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
or
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md).

**What stays usable.** Each row keeps its `item_id`, a number that says
which item it belongs to (`1` = first item, `2` = second item, ...). So
you can still join outside data by number, e.g. with
`join_criterion(res, crit, key_col = "item_id", by = "item_id")`.

**What needs the items again.** Functions that need the texts stop with
an error on a stripped result. Give them the items through their `items`
argument:
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
(when joining on item text),
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
and
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md).

Calling `remove_items()` twice does no harm.

**What is removed.** The item vector in the stored settings
(`metadata$call_args$items` becomes `NULL`), any copy of the items
inside the stored function call (`metadata$call`), the
`failure_response` column, because a model's answer can repeat the item
text, and the answers quoted in `failure_reason` (e.g. a value that
could not be converted to a number). Text fields of your
`response_schema` are the model's answers and are kept; if the model may
repeat the item there, remove or edit those columns yourself. The number
of items is kept in `metadata$n_items`, so
[print()](https://tima97.github.io/llmsim/reference/print.sim_result.md)
and
[summary()](https://tima97.github.io/llmsim/reference/summary.sim_result.md)
can still show it.

**Fingerprint of the run.** `metadata$call_args_hash` is a fingerprint
of the run's settings, computed with the items included. It still
describes the original run. Recomputing it from a stripped result gives
a different value; this is expected and not an error.

## Examples

``` r
res <- remove_items(example_sim)   # remove the item texts before saving
res$metadata$call_args$items       # NULL
#> NULL
res                                # still prints and analyzes
#> sim_result object
#>   Number of conditions : 240
#>   Rows                 : 4800
#>   Columns              : 18
#>   Models               : gemma3:4b, gemma3:12b, llama3.1:8b
#>   Items                : 20
#>   Factors:
#>     example: 4 levels: no_example, lower_anchor, upper_anchor, both_anchors
#>   Iterations           : 20
#>   Total failed calls   : 3 of 4800 (0.1%); see failure_reason, failure_response
#>     outside value_range: 3 of these 3
#>   Duration             : 1699.9 seconds
#>   Energy               : 0.0922 kWh
```
