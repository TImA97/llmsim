## Resubmission

This is a resubmission. I withdrew the first submission (version 0.1.0,
submitted on 2026-12-07) before it was reviewed, because the example
study contained an error. In this version I have:

* Corrected the rating examples in the example prompt (vignettes, README
  and `data-raw/example_llm_sim_data.R`): the prompt asks for valence
  ratings, but the examples were taken from an arousal scale.
* Regenerated the example data `example_sim` with the corrected prompt and
  updated its documentation and the vignette text that describes it.
* Increased the version number to 0.1.1.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

The note lists, besides the new submission, one DOI that does not resolve
yet:

```
Found the following (possibly) invalid DOIs:
  DOI: 10.32614/CRAN.package.llmsim
    From: inst/CITATION
    Status: 404
```

This is the DOI that CRAN assigns to the package; it is registered only
once the package is published on CRAN, so it cannot resolve before
acceptance. The same holds for the CRAN address
<https://CRAN.R-project.org/package=llmsim> in the same citation entry,
should it be reported.

Checked with `R CMD check --as-cran` on:

* local Ubuntu 24.04, R 4.6.2 (including the PDF manual)
* win-builder (Windows Server 2022), R-devel (2026-12-09 r91045 ucrt):
  1 note, as above
* macOS builder (macOS 26.6, arm64), R 4.6.1 Patched: OK
* GitHub Actions: Ubuntu (R release and oldrel-1), macOS (R release),
  Windows (R release)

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
