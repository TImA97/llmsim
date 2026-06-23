# Silence R CMD CHECK notes for tidyselect/dplyr nse symbols
utils::globalVariables(
  c("%>%", ".data", "across", "all_of", "cur_data", "desc",
    "n", "n_na", "na_rate", "sd",
    "correlation", "cor_lb", "cor_ub",
    "mae", "rmse", "n_samples", "item_id", "item_text")
)

#' @importFrom stats complete.cases setNames
#' @importFrom scales number_format
NULL
