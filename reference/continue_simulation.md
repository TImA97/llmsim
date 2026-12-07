# Resume an interrupted run

Use this after a run was interrupted, e.g. because R crashed, the
computer restarted, the server went down or you pressed Esc / Ctrl-C.
The run continues where it stopped: calls that were already saved are
not made again. You only need the folder of the checkpoint; all other
settings are read from it.

## Usage

``` r
continue_simulation(
  checkpoint_dir,
  checkpoint = checkpoint_options(),
  verbose = TRUE,
  show_errors = FALSE,
  strip_items = NULL,
  ...
)
```

## Arguments

- checkpoint_dir:

  The folder you gave in `checkpoint_options(dir = ...)` when you
  started the run, e.g. `"my_checkpoints"`. It must contain
  `checkpoint.rds`.

- checkpoint:

  Settings for the resumed run, created with
  [`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md):
  how often to save (`interval`, default `50`) and whether to delete the
  checkpoint after the run (`cleanup`, default `TRUE`). Its `dir` can be
  left out; if given, it must be `checkpoint_dir`.

- verbose:

  `TRUE` or `FALSE`. If `TRUE` (default), a progress bar and messages
  are shown.

- show_errors:

  `TRUE` or `FALSE`. If `TRUE`, a message is printed for each failed
  call. Default `FALSE`: failures are recorded in the `failure_reason`
  column, which you can inspect after the run.

- strip_items:

  Optional `TRUE` or `FALSE`: whether the item texts are left out of the
  finished result (see
  [`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md)).
  `NULL` (default) uses the setting of the original run. The checkpoint
  itself always contains the items, so the run can be resumed either
  way.

- ...:

  Further arguments passed to
  [`ellmer::chat()`](https://ellmer.tidyverse.org/reference/chat-any.html),
  e.g. an API key (see Details).

## Value

A `sim_result` object, the same as from an uninterrupted run of
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).

## Details

A checkpoint is a file (`checkpoint.rds`) in which
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
saves the results so far, together with all settings of the run. It is
written only if you set a folder with
`checkpoint = checkpoint_options(dir = ...)` when you started the run.

The finished result is the same as if the run had not been interrupted:
same rows, same seeds (the random starting values of the models) and
same settings.

Calling
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
again with exactly the same arguments and the same checkpoint folder
resumes the run as well; `continue_simulation()` saves you from typing
them again.

**API keys and other credentials.** Credentials (API keys, tokens,
passwords, authentication headers) are never stored in a checkpoint. If
the run needs one and it is not set as an environment variable (e.g.
`OPENAI_API_KEY`), pass it again through `...`. Other options you passed
through `...` in the original run (e.g. `api_args`) are stored and
reused automatically, so you do not need to repeat them. Giving such an
option a different value is refused with an error, because it would
change the remaining calls.

**Settings that cannot be changed.** All settings of
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
(models, items, iterations, retries, ...) come from the checkpoint and
cannot be changed through `...`, so that the remaining calls are made
exactly like the saved ones. Use the arguments of this function for the
few settings that may change (saving, messages, item removal). Other
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
arguments given in `...` are dropped with a warning. Arguments whose
names look like a typo of an
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
argument also give a warning, but are still passed to
[`ellmer::chat()`](https://ellmer.tidyverse.org/reference/chat-any.html).

**Time stamps.** `iteration_start_time` and `duration_ms` show when and
how long each call actually ran. `metadata$start_time` is the start of
the original run, so `metadata$total_seconds` includes the time during
which the run was stopped.

## See also

[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md)
to repeat a finished run from the start;
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
to add new calls to a finished run.

## Examples

``` r
if (FALSE) { # \dontrun{
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5.",
  items = c("Item A", "Item B", "Item C"),
  models = "llama3.1:8b",
  system_prompt = "You are a helpful rater."
)

# Start a run that saves its progress in the folder "my_checkpoints"
result <- llm_simulation(design, iterations = 100, provider = "ollama",
    response_schema = ellmer::type_object(rating = ellmer::type_integer()),
    checkpoint = checkpoint_options(dir = "my_checkpoints"))

# If the run is interrupted, continue it later from that folder:
result <- continue_simulation("my_checkpoints")
} # }
```
