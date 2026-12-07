# Get a column of a result with `$`

A result has two parts: `data`, the table with one row per model call,
and `metadata`, the stored settings and run information. The `$`
operator gives you both parts and, as a shortcut, any column of the data
table.

## Usage

``` r
# S3 method for class 'sim_result'
x$name
```

## Arguments

- x:

  A result from
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
  (a `sim_result` object).

- name:

  The name of a column, or `data` or `metadata`. Written without quotes
  after the `$`, e.g. `res$model`.

## Value

The data table, the metadata list, or the requested column.

## Details

- `res$data` returns the whole data table.

- `res$metadata` returns the metadata list.

- `res$rating` returns the column `rating` of the data table, the same
  as `res$data$rating`.

A name that is not a column gives `NULL`, as for a normal data frame.

## Examples

``` r
# A column of the data, e.g. the ratings
head(example_sim$rating)
#> [1] 2 2 2 2 2 2

# The two parts of the result
names(example_sim$metadata)
#>  [1] "call"            "call_args"       "call_args_hash"  "condition_grid" 
#>  [5] "seeds"           "start_time"      "end_time"        "total_seconds"  
#>  [9] "endpoints"       "run_order"       "energy_blocks"   "package_version"
#> [13] "ellmer_version"  "r_version"       "session_info"    "factor_mappings"
#> [17] "value_range"    
dim(example_sim$data)
#> [1] 4800   18
```
