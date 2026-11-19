# Spell check of the help pages, vignettes, README and DESCRIPTION. Words
# that are correct but unknown to the dictionary (names, technical terms)
# are listed in inst/WORDLIST. Fails on a new misspelled word; skipped on
# CRAN, whose dictionaries may differ.
if (requireNamespace("spelling", quietly = TRUE)) {
  spelling::spell_check_test(vignettes = TRUE, error = TRUE, skip_on_cran = TRUE)
}
