# Example result of a simulation study

The result of the run shown in
[`vignette("getting-started", package = "llmsim")`](https://tima97.github.io/llmsim/articles/getting-started.md),
shipped with the package so that you can try the analysis and plotting
functions without running a language model. Three local models rated how
positive or negative 20 English multi-word expressions (e.g. "hit rock
bottom", "piece of cake") feel, on a scale from 1 (very negative) to 9
(very positive). The prompt contained either no examples or examples of
words at the low end, the high end or both ends of the scale (factor
`example`). Each combination was asked 20 times.

Use it together with
[example_criterion](https://tima97.github.io/llmsim/reference/example_criterion.md),
e.g. with
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md),
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)
or
[`plot_boot_correlations()`](https://tima97.github.io/llmsim/reference/plot_boot_correlations.md).

## Usage

``` r
example_sim
```

## Format

A `sim_result` object (see
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md),
section Value) with two parts:

- `data`:

  A data frame with 4,800 rows, one per model call: 20 items × 4 levels
  of `example` × 3 models × 20 iterations. The columns describe the
  condition (`condition_id`, `iteration`, `item_id`, `system_prompt`,
  `example`, `model`), the call (`temperature`, `seed`,
  `iteration_start_time`, `duration_ms`, `tokens_in`, `tokens_out`,
  `cost_usd`, `energy_kwh_share`, `number_of_retries`, `failure_reason`,
  `failure_response`) and the answer (`rating`, a whole number from 1 to
  9). `cost_usd` is `NA` because local models have no price.

- `metadata`:

  The settings of the run, the seeds, the model versions
  (`metadata$endpoints`), the measured energy (`metadata$energy_blocks`)
  and the texts behind the factor labels (`metadata$factor_mappings`).
  The item texts are in `metadata$call_args$items`.

## Source

Created with the script `data-raw/example_llm_sim_data.R` in the package
repository on 2026-12-02, with llmsim 0.1.0, ellmer 0.5.0, R 4.6.2 and
Ollama 0.40.16, using `set.seed(2026)` before the run. The design of the
prompt and the factor follows Martínez et al. (2024); the expressions
are an illustrative set, not the stimuli of that study.

## Details

**Rejected answers.** The run used
`value_range = list(rating = c(1, 9))`. Three answers of `llama3.1:8b`
were outside this range (-5, -8 and -9); their `rating` is `NA`,
`failure_reason` records the value and `failure_response` the model's
complete answer. No call failed for technical reasons.

**Models.** `gemma3:4b`, `gemma3:12b` and `llama3.1:8b`, run with Ollama
on a local computer, all with 4-bit quantization (Q4_K_M), temperature

1.  The exact versions (digests) are in
    `example_sim$metadata$endpoints`.

## References

Martínez, G., Molero, J. D., González, S., Conde, J., Brysbaert, M., &
Reviriego, P. (2024). Using large language models to estimate features
of multi-word expressions: Concreteness, valence, arousal. *Behavior
Research Methods, 57*(1), 5.
[doi:10.3758/s13428-024-02515-z](https://doi.org/10.3758/s13428-024-02515-z)

## See also

[example_criterion](https://tima97.github.io/llmsim/reference/example_criterion.md)
for criterion values of the same items.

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
summary(example_sim)
#> Summary of simulation
#> ---------------------
#>   Package   : llmsim 0.1.0; ellmer 0.5.0
#>   R         : R version 4.6.2 (2026-10-29)
#>   Server    : ollama 0.40.16: all 3 models
#>   Run       : 2026-12-02 09:58:26 to 2026-12-02 10:26:45
#>   Duration  : 1699.9 seconds
#>   Energy    : 0.0922 kWh
#>   Items     : 20
#>   Iterations: 20
#>   Models    : gemma3:4b, gemma3:12b, llama3.1:8b
#>   Factors:
#>     example: 4 levels: no_example, lower_anchor, upper_anchor, both_anchors
#> 
#> Missingness report:
#>        model      example   n n_na n_out_of_range na_rate flagged
#>  llama3.1:8b   no_example 400    1              1   0.002   FALSE
#>  llama3.1:8b lower_anchor 400    1              1   0.002   FALSE
#>  llama3.1:8b both_anchors 400    1              1   0.002   FALSE
#>    gemma3:4b   no_example 400    0              0   0.000   FALSE
#>    gemma3:4b lower_anchor 400    0              0   0.000   FALSE
#>    gemma3:4b upper_anchor 400    0              0   0.000   FALSE
#>    gemma3:4b both_anchors 400    0              0   0.000   FALSE
#>   gemma3:12b   no_example 400    0              0   0.000   FALSE
#>   gemma3:12b lower_anchor 400    0              0   0.000   FALSE
#>   gemma3:12b upper_anchor 400    0              0   0.000   FALSE
#>   gemma3:12b both_anchors 400    0              0   0.000   FALSE
#>  llama3.1:8b upper_anchor 400    0              0   0.000   FALSE
#> 
#> Values outside value_range: 3 of 4800 calls (0.1%)
#> 
#> Summary statistics (across all items):
#>   column      mean  med   sd   se       95% CI 
#>   rating      5.02 5.00 2.02 0.03 [4.96, 5.07] 
#> 
#> Per-factor breakdowns:
#> 
#>   Factor: model (3 levels)
#>     column      level        mean  med   sd   se       95% CI 
#>     rating      gemma3:4b    4.59 4.00 2.09 0.05 [4.49, 4.69] 
#>     rating      gemma3:12b   4.85 5.00 1.96 0.05 [4.75, 4.95] 
#>     rating      llama3.1:8b  5.61 6.00 1.88 0.05 [5.52, 5.70] 
#> 
#> 
#>   Factor: example (4 levels)
#>     column      level         mean  med   sd   se       95% CI 
#>     rating      no_example    5.21 6.00 2.04 0.06 [5.10, 5.33] 
#>     rating      lower_anchor  5.19 6.00 2.06 0.06 [5.07, 5.30] 
#>     rating      upper_anchor  4.76 5.00 1.97 0.06 [4.65, 4.87] 
#>     rating      both_anchors  4.90 5.00 2.00 0.06 [4.79, 5.02] 
#> 
#> 
#> Slimmed factors (text that was abbreviated to shorter labels):
#>   example              4 levels
#> 

# The item texts behind item_id
example_sim$metadata$call_args$items
#>  [1] "hit rock bottom"            "bite the bullet"           
#>  [3] "break the ice"              "spill the beans"           
#>  [5] "let the cat out of the bag" "on the fence"              
#>  [7] "once in a blue moon"        "kick the bucket"           
#>  [9] "beat around the bush"       "cut corners"               
#> [11] "in a nutshell"              "sooner or later"           
#> [13] "pros and cons"              "wild goose chase"          
#> [15] "the ball is in your court"  "throw in the towel"        
#> [17] "a blessing in disguise"     "better late than never"    
#> [19] "piece of cake"              "under the weather"         
```
