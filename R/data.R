#' Example result of a simulation study
#'
#' @description
#' The result of the run shown in `vignette("getting-started", package =
#' "llmsim")`, shipped with the package so that you can try the analysis and
#' plotting functions without running a language model. Three local models
#' rated how positive or negative 20 English multi-word expressions (e.g.
#' "hit rock bottom", "piece of cake") feel, on a scale from 1 (very
#' negative) to 9 (very positive). The prompt contained either no examples
#' or examples of words at the low end, the high end or both ends of the
#' scale (factor `example`). Each combination was asked 20 times.
#'
#' Use it together with [example_criterion], e.g. with [join_criterion()],
#' [evaluate_correlations()] or [plot_boot_correlations()].
#'
#' @format A `sim_result` object (see [llm_simulation()], section Value)
#'   with two parts:
#'   \describe{
#'     \item{`data`}{A data frame with 4,800 rows, one per model call: 20
#'       items × 4 levels of `example` × 3 models × 20 iterations. The
#'       columns describe the condition (`condition_id`, `iteration`,
#'       `item_id`, `system_prompt`, `example`, `model`), the call
#'       (`temperature`, `seed`, `iteration_start_time`, `duration_ms`,
#'       `tokens_in`, `tokens_out`, `cost_usd`, `energy_kwh_share`,
#'       `number_of_retries`, `failure_reason`, `failure_response`) and the
#'       answer (`rating`, a whole number from 1 to 9). `cost_usd` is `NA`
#'       because local models have no price.}
#'     \item{`metadata`}{The settings of the run, the seeds, the model
#'       versions (`metadata$endpoints`), the measured energy
#'       (`metadata$energy_blocks`) and the texts behind the factor labels
#'       (`metadata$factor_mappings`). The item texts are in
#'       `metadata$call_args$items`.}
#'   }
#'
#' @details
#' **Rejected answers.** The run used `value_range = list(rating = c(1, 9))`.
#' Three answers of `llama3.1:8b` were outside this range (-5, -8 and -9);
#' their `rating` is `NA`, `failure_reason` records the value and
#' `failure_response` the model's complete answer. No call failed for
#' technical reasons.
#'
#' **Models.** `gemma3:4b`, `gemma3:12b` and `llama3.1:8b`, run with Ollama
#' on a local computer, all with 4-bit quantization (Q4_K_M), temperature
#' 1. The exact versions (digests) are in `example_sim$metadata$endpoints`.
#'
#' @source Created with the script `data-raw/example_llm_sim_data.R` in the
#'   package repository on 2026-12-02, with llmsim 0.1.0, ellmer 0.5.0,
#'   R 4.6.2 and Ollama 0.40.16, using `set.seed(2026)` before the run. The
#'   design of the prompt and the factor follows Martínez et al. (2024); the
#'   expressions are an illustrative set, not the stimuli of that study.
#'
#' @references Martínez, G., Molero, J. D., González, S., Conde, J.,
#'   Brysbaert, M., & Reviriego, P. (2024). Using large language models to
#'   estimate features of multi-word expressions: Concreteness, valence,
#'   arousal. *Behavior Research Methods, 57*(1), 5.
#'   \doi{10.3758/s13428-024-02515-z}
#'
#' @seealso [example_criterion] for criterion values of the same items.
#'
#' @examples
#' example_sim
#' summary(example_sim)
#'
#' # The item texts behind item_id
#' example_sim$metadata$call_args$items
"example_sim"

#' Example criterion values for the example result
#'
#' @description
#' Made-up criterion values for the 20 items of [example_sim], on the same
#' 1-9 scale. Use them to try [join_criterion()] and the functions that
#' compare model answers with a criterion.
#'
#' **These values are invented for demonstration.** They are not human
#' ratings or published norms and must not be used for research.
#'
#' @format A data frame with 20 rows and 2 columns:
#'   \describe{
#'     \item{`item_text`}{The item, as in
#'       `example_sim$metadata$call_args$items`.}
#'     \item{`gold_rating`}{The criterion value (number between 1 and 9).}
#'   }
#'
#' @source Written by the package authors; see
#'   `data-raw/example_llm_sim_data.R` in the package repository.
#'
#' @seealso [example_sim] for the simulation result.
#'
#' @examples
#' head(example_criterion)
#'
#' joined <- join_criterion(example_sim, example_criterion,
#'                          key_col = "item_text", add_cols = "gold_rating")
#' evaluate_correlations(joined, llm_col = "rating",
#'                      criterion_col = "gold_rating", group_by = "model")
"example_criterion"
