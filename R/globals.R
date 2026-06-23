# Silence R CMD CHECK notes for tidyselect/dplyr nse symbols
utils::globalVariables(
  c("%>%", ".data", "across", "all_of", "cur_data", "desc",
    "n", "n_na", "na_rate", "sd",
    "cor", "correlation", "cor_lb", "cor_ub",
    "cor_mcse_ci_lb", "cor_mcse_ci_ub",
    "cor_lb_mean", "cor_ub_mean",
    "mae", "rmse", "n_samples", "item_id", "item_text")
)

#' @importFrom stats complete.cases setNames
#' @importFrom scales number_format
NULL
