# Settings for saving progress during a run

Creates the settings for the `checkpoint` argument of
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
(and of
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
and
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)).
A checkpoint is a file with all answers collected so far, so that an
interrupted run can continue where it stopped.

## Usage

``` r
checkpoint_options(dir = NULL, interval = 50, cleanup = TRUE)
```

## Arguments

- dir:

  A folder for saving progress, as text, e.g. `"checkpoints/study1"`.
  Default `NULL`: nothing is saved during the run, which is fine for
  short runs.

- interval:

  How many calls run between two saves: a whole number of at least 1.
  Default `50`. A smaller number loses less work after a crash, but
  saves more often. The same number also sets the length of the energy
  measurement blocks (see `track_energy` in
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)),
  also when `dir` is `NULL`.

- cleanup:

  `TRUE` or `FALSE`. With `TRUE` (default), the checkpoint file is
  deleted once the run has finished and the result is complete; the
  folder is deleted too if it is then empty. With `FALSE`, the
  checkpoint is kept, e.g. as a record of the run. After an error or
  interruption it is always kept.

## Value

A `checkpoint_options` object (a list with `dir`, `interval` and
`cleanup`).

## Details

A checkpoint is saved as `checkpoint.rds` in the folder `dir` every
`interval` calls, and also when the run stops because of an error or
because you interrupt it (Ctrl-C or Esc). The folder is created if it
does not exist.

**Continuing a run.** Call
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
with the same folder, or call
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
again with the same arguments. The run then starts after the last saved
call. If the folder holds a checkpoint from a run with other settings,
you get an error instead.

**What may change when continuing.** Settings that do not change the
calls themselves: `delay`, `max_text_length`, `track_energy`,
`strip_items`, `interval` and `cleanup` of the checkpoint, `verbose`,
`show_errors`, and credentials such as an API key. Everything else (the
design, `iterations`, `provider`, `host_url`, `response_schema`,
`value_range`, `seeds`, `ellmer_params`, `call_order`, the retry
settings and other `...` options) must be the same as in the interrupted
run. To apply a different `value_range` afterwards, use
[`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md)
on the finished result.

The server version and the model files are also compared, for providers
that report them (such as Ollama): if a model now runs on another server
version or with other model files than in the saved part of the run, you
get a warning, and `metadata$endpoints` of the result records both
versions (e.g. `"0.12.9, 0.40.16"`).

Use a fixed folder, not
[`tempfile()`](https://rdrr.io/r/base/tempfile.html), so that the
checkpoint is still there if R crashes.

## See also

[`retry_options()`](https://tima97.github.io/llmsim/reference/retry_options.md)
for the retry settings.

## Examples

``` r
# Save every 50 calls into the folder "checkpoints/study1"
checkpoint_options(dir = "checkpoints/study1")
#> Checkpoint settings
#>   Folder:   checkpoints/study1
#>   Interval: every 50 calls
#>   Cleanup:  delete after a successful run

# Save more often and keep the checkpoint after the run
checkpoint_options(dir = "checkpoints/study1", interval = 10, cleanup = FALSE)
#> Checkpoint settings
#>   Folder:   checkpoints/study1
#>   Interval: every 10 calls
#>   Cleanup:  keep
```
