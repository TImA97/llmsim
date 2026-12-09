# Re-check the value range of an existing result

Applies a `value_range` (same syntax as in
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md))
to a result you already have. Out-of-range values become `NA` and the
reason is appended to `failure_reason`, exactly as if the range had been
set during the run. Use this when you decided on a range after the run,
or want a stricter one than the run used.

## Usage

``` r
apply_value_range(sim_result, value_range)
```

## Arguments

- sim_result:

  The result to check: a `sim_result` object from
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md),
  [`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
  or
  [`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md).

- value_range:

  Named list of ranges, one `c(minimum, maximum)` entry per schema field
  to check; bounds inclusive, `NA` leaves an end open (see `value_range`
  in
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)).

## Value

A copy of `sim_result` with the out-of-range values set to `NA` and the
reasons appended to `failure_reason`. The object you pass in is not
changed, so assign the return value
(`res <- apply_value_range(res, list(rating = c(1, 9)))`).

## Details

**Only stricter, never more lenient.** A value that is already `NA` (no
answer, an answer that did not fit the schema, or a value rejected by
the run's own `value_range`) stays `NA`: a wider range cannot bring a
rejected value back. The rejected value itself is in `failure_reason`.

**`failure_response` is not touched.** The model's answer is no longer
available after the run, so values rejected by this function keep
`failure_response` as it is (usually `NA`); only `failure_reason`
records what the value was.

**What is recorded.** `result$metadata$value_range` holds the rule that
is in force after all checks: the range set during the run combined with
every range applied afterwards (the higher minimum and the lower maximum
count). For a combined result (from
[`combine_simulations()`](https://tima97.github.io/llmsim/reference/combine_simulations.md)
or
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md))
it is a list with one such rule per run, and each entry is checked in
every run whose schema has that field.
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
uses this rule for the new calls, so a range applied here also applies
to calls added later.

## See also

The `value_range` argument of
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
to check during the run;
[`missingness_report()`](https://tima97.github.io/llmsim/reference/missingness_report.md)
for the `n_out_of_range` column.

## Examples

``` r
# The example run used c(1, 9); reject the scale ends as well
res <- apply_value_range(example_sim, list(rating = c(2, 8)))
#> apply_value_range(): 114 values are outside the value range; set to NA, with the original value recorded in failure_reason.
missingness_report(res, group_by = "model")
#>         model    n n_na n_out_of_range  na_rate flagged
#> 1   gemma3:4b 1600   50             50 0.031250   FALSE
#> 2  gemma3:12b 1600   47             47 0.029375   FALSE
#> 3 llama3.1:8b 1600   19             19 0.011875   FALSE
res$metadata$value_range
#> $rating
#> [1] 2 8
#> 
```
