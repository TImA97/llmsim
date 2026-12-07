# Load a simulation archive

Opens a simulation archive made with
[`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md)
and returns the result stored in it. You can then analyze the result as
usual, or run the study again with
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md).

## Usage

``` r
read_simulation_archive(path)
```

## Arguments

- path:

  File name of the archive, ending in `.tar.gz`, e.g.
  `"my_study.tar.gz"`.

## Value

The stored result, a `sim_result` object.

## Details

A warning is given if the archive was made with another version of
llmsim than the one you have installed, because results and behavior can
differ between versions.

Only the stored result (`sim_result.rds`) is loaded. The other files in
the archive (settings as text, session information, ...) are for
reading; open the archive with any archive program to see them.

## Examples

``` r
archive_file <- file.path(tempdir(), "my_study.tar.gz")
archive_simulation(example_sim, archive_file)
loaded <- read_simulation_archive(archive_file)
#> Warning: Result was created with llmsim 0.1.0 and ellmer 0.5.0; installed are llmsim 0.1.1 and ellmer 0.5.2. Results of new calls may differ.
loaded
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

if (FALSE) { # \dontrun{
# Repeat the run with the same seeds (needs the models of the run)
same <- replicate_simulation(loaded, seeds = "same")
} # }
```
