## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

Checked with `R CMD check --as-cran` on:

* local Ubuntu, R 4.6.2
* win-builder, R-devel (TODO: run `devtools::check_win_devel()`)
* macOS builder, R-release (TODO: run `devtools::check_mac_release()`)
* GitHub Actions: Ubuntu, Windows, macOS (TODO: once the repository is public)

## Examples and vignettes

The functions that send prompts to a language model (`llm_simulation()`,
`continue_simulation()`, `extend_simulation()`, `replicate_simulation()`)
need a running model server (e.g. 'Ollama') or an API key for a commercial
provider. Their examples are therefore wrapped in `\dontrun{}`, and the
vignette chunks that call a model are not evaluated. All other examples
and vignette chunks run on the example data shipped with the package
(`example_sim`, `example_criterion`).

## Optional Python dependency

Energy tracking uses the Python package 'codecarbon' through 'reticulate'
(in Suggests). It is optional and off unless a local model is used, the
package never installs Python or 'codecarbon', and the tests and examples
do not use it.

## Method references

The package implements the simulation-based workflow for evaluating
ratings from large language models described in Angelike & Heck (2026,
preprint, <doi:10.31234/osf.io/xphm9_v2>), which `citation("llmsim")`
lists. A paper describing the package itself will follow after its
release on CRAN; we will add it to the citation then.

## Downstream dependencies

There are currently no downstream dependencies for this package.
