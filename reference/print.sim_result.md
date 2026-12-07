# Print a short overview of a result

Shows the main facts about a simulation result in the console. R calls
this automatically when you type the name of a result, e.g. `res`.

## Usage

``` r
# S3 method for class 'sim_result'
print(x, ...)
```

## Arguments

- x:

  A result from
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  (a `sim_result` object).

- ...:

  Not used.

## Value

`x`, unchanged and invisibly (nothing extra is printed).

## Details

The overview lists the number of conditions (distinct rows of the
design, i.e. combinations of model, system prompt, item and factor
levels), the number of rows and columns of the data, the models, items,
factors and iterations, and how long the run took.

**Total failed calls** are calls that produced no valid answer, e.g.
because the server was unreachable, the answer did not match the
response schema, or a numeric answer lay outside a `value_range`. Their
reason is in the `failure_reason` column, the model's complete answer
(if one arrived) in `failure_response`. Their answer fields are `NA`;
[`missingness_report()`](https://tima97.github.io/llmsim/reference/missingness_report.md)
shows how many per model and condition.

**outside value_range**, shown below the total, is the part of these
calls whose numeric answer was rejected because it lay outside a
`value_range` (set in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
or applied later with
[`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md)).
It is shown only when there are such calls.

**Energy** is shown only when energy was measured during the run (see
`track_energy` in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).

For a combined result (from
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
or
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md))
one line per original run is shown.

## See also

[`summary.sim_result()`](https://tima97.github.io/llmsim/reference/summary.sim_result.md)
for statistics of the responses.

## Examples

``` r
example_sim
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
print(example_sim)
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
