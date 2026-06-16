# Silence R CMD CHECK notes for tidyselect/dplyr nse symbols
utils::globalVariables(
  c("%>%", ".data", "across", "all_of", "cur_data", "desc",
    "n", "n_na", "na_rate", "sd")
)
