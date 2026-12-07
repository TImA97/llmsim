# Run an LLM simulation study

Sends every prompt of a study design to the language models and collects
their answers. Describe your study first with
[`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md),
then pass the design to this function.

## Usage

``` r
llm_simulation(
  design,
  iterations,
  provider = "ollama",
  host_url = NULL,
  response_schema = NULL,
  value_range = NULL,
  seeds = NULL,
  checkpoint = checkpoint_options(),
  retry = retry_options(),
  max_text_length = 20,
  verbose = TRUE,
  show_errors = FALSE,
  ellmer_params = NULL,
  delay = 0,
  track_energy = "auto",
  strip_items = FALSE,
  call_order = "grid",
  ...
)
```

## Arguments

- design:

  The study design, created with
  [`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md).
  It holds the prompt template, the items, the models, the system
  prompts and the factors.

- iterations:

  How often each condition is sent to its model: a whole number of at
  least 1. One iteration is one repetition of exactly the same prompt.
  Language models answer with some randomness, so several iterations
  show how much the answers vary.

  The run makes (number of conditions) x `iterations` calls. For
  example, a design with 12 conditions and `iterations = 5` makes 60
  calls.

- provider:

  The service that runs the models, e.g. `"ollama"`, `"lmstudio"`,
  `"openai"`, `"anthropic"`, `"google_gemini"`, `"groq"` or
  `"openrouter"`. Any provider name known to
  [`ellmer::chat()`](https://ellmer.tidyverse.org/reference/chat-any.html)
  works. Default `"ollama"`.

  **Your own server.** If you run models on a server that offers the
  OpenAI interface (vLLM, SGLang, a university service, ...), use
  `provider = "openai_compatible"` together with the server's address in
  `host_url`, e.g. `host_url = "http://my-server:8000/v1"`. For LM
  Studio, `provider = "lmstudio"` uses
  [`ellmer::chat_lmstudio()`](https://ellmer.tidyverse.org/reference/chat_lmstudio.html):
  give the address with or without a trailing `/v1`, both work. Before
  each call, 'ellmer' checks that LM Studio is running and that the
  model is available there; if not, the run stops with 'ellmer's
  message.

  **Models from different providers in one design.** Put the provider in
  front of the model name, separated by `/`:
  `models = c("ollama/llama3.1:8b", "openai/gpt-4.1-nano")`. A model
  without such a prefix uses `provider`.

  **Model names that contain a `/`.** OpenRouter, LM Studio and similar
  services name models after their maker, e.g. `"openai/gpt-oss-20b"`.
  If `provider` is one of these services (`"openrouter"`, `"lmstudio"`,
  `"openai_compatible"`, `"vllm"`, ...), such names are used as they
  are: `"openai/gpt-oss-20b"` then means "this model on your LM Studio",
  not "a model at OpenAI". To combine such a service with other
  providers, add the service name in front:
  `models = c("ollama/llama3.1:8b", "openrouter/openai/gpt-4o-mini")`.

- host_url:

  The web address (URL) of the server that runs the models, as text.
  Default `NULL`, which uses the provider's usual address:

  - `"ollama"`: the environment variable `OLLAMA_BASE_URL` if it is set,
    otherwise `"http://localhost:11434"`.

  - `"lmstudio"`: the environment variable `LMSTUDIO_BASE_URL` if it is
    set, otherwise `"http://localhost:1234"`.

  - Cloud providers (OpenAI, Anthropic, ...): the provider's official
    address, which ellmer knows.

  **One address for all models.** A single URL, e.g.
  `host_url = "http://gpu-server:11434"`, applies to all models that use
  `provider`. Models with another provider in front of their name (e.g.
  `"openai/gpt-4.1-nano"` in an Ollama design) keep that provider's own
  address.

  **Your own server.** With `provider = "openai_compatible"` a URL is
  required. It must point to the base of the server's interface, which
  usually ends in `/v1`, e.g. `"http://my-server:8000/v1"`.

  **A different address per model.** Pass a vector whose names are the
  model names:
  `c("ollama/llama3.1:8b" = "http://gpu-server:11434", "lmstudio/qwen/qwen3-8b" = "http://localhost:1234")`.
  Models that are not listed use their provider's usual address.

  The address used for each model is stored in
  `result$metadata$endpoints`. For Ollama servers this table also
  records the exact model version (digest), the model size, its
  quantization (how strongly the model was compressed) and the Ollama
  version (`server_version`).

- response_schema:

  The form the model's answer must take, built with ellmer's `type_*()`
  functions. Default `NULL`, which asks for a single whole-number rating
  and gives a warning.

  The models are asked for "structured output": instead of free text,
  they fill in fields that you define. You describe the fields as an
  object, e.g.
  `ellmer::type_object(rating = ellmer::type_integer("Rating from 1 to 5"))`.
  The text inside
  [`type_integer()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  tells the model what the field means.

  **Result columns.** Each field becomes a column of the result, with a
  matching type:
  [`type_integer()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  gives whole numbers,
  [`type_number()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  decimal numbers,
  [`type_boolean()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  `TRUE`/`FALSE`, and
  [`type_string()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  or
  [`type_enum()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  text. Lists
  ([`type_array()`](https://ellmer.tidyverse.org/reference/type_boolean.html))
  and nested objects are stored as JSON text, e.g. `["a","b"]`.

  **Answers that do not fit.** If a value cannot be converted to its
  type (e.g. `"seven"` for a whole number), it is stored as `NA` and the
  `failure_reason` column says why.

  **Field names.** They must differ from the built-in result columns
  (see the Value section) and from your factor names.

- value_range:

  Which numeric answers are valid, as a named list with one
  `c(minimum, maximum)` entry per field of `response_schema`, e.g.
  `list(rating = c(1, 9), confidence = c(0, NA))`. Default `NULL`: no
  check. Both bounds are part of the valid range (for `c(1, 9)`, both 1
  and 9 are valid answers); `NA` leaves one end open, so `c(0, NA)`
  means "at least 0".

  **Only numbers.** Entries are allowed only for fields declared with
  [`ellmer::type_integer()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  or
  [`ellmer::type_number()`](https://ellmer.tidyverse.org/reference/type_boolean.html).
  To restrict text answers to a set of words, use
  [`ellmer::type_enum()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  in the schema.

  **Answers outside the range** are not used in the analyses: the value
  becomes `NA`, `failure_reason` says what the model answered and why it
  was rejected (e.g.
  `Field 'rating': 12 is outside the value range 1 to 9`), and
  `failure_response` keeps the model's answer, as for other invalid
  answers. The other fields of the same call are kept. There are no
  retries: with the same seed a retry would usually give the same answer
  again, and a new seed would break reproducibility.

  **Tip.** The range is only checked after the answer arrives; the model
  is not told about it. State the range in the prompt or in the field
  description as well (e.g. `type_integer("Rating from 1 to 9")`). With
  `verbose = TRUE` (default), a message before the first call names
  every bound that appears neither in the prompt (template, factor
  levels, system prompts) nor in the field description; the run goes on.
  This is a plain search for the number: a bound written as a word
  (`"nine"`) is not found, and the number used elsewhere (`"9 words"`)
  counts as stated. To check a result you already have, use
  [`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md).

- seeds:

  The random seeds, as a vector of whole numbers with one seed per call.
  Default `NULL`, which draws them for you.

  A seed is a number that fixes the model's random choices. The same
  prompt sent with the same seed to the same model should give the same
  answer, so seeds make a run repeatable.

  **Drawn seeds.** With `seeds = NULL`, different seeds between 1 and
  1,000,000,000 are drawn with R's random number generator. Call
  [`set.seed()`](https://rdrr.io/r/base/Random.html) before the run to
  make this draw repeatable.

  **Your own seeds.** Give exactly one seed per call, i.e. (number of
  conditions) x `iterations` seeds. They are used in the order of the
  rows of `design$design`, with all iterations of a condition next to
  each other.

  **Repeating a run.** The seeds used are always stored in
  `result$metadata$seeds`. Pass them back through `seeds`, or use
  `replicate_simulation(seeds = "same")`.

  **Limits.** Only some providers use seeds (e.g. Ollama,
  OpenAI-compatible servers, Gemini). Others ignore them (e.g. OpenAI,
  Anthropic): their calls are sent without a seed, their `seed` column
  is `NA`, and you get a warning. Even with a seed, answers can differ
  between computers, software versions and model updates.

- checkpoint:

  Settings for saving progress during the run, created with
  [`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md),
  e.g. `checkpoint = checkpoint_options(dir = "checkpoints/study1")`.
  Default
  [`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md):
  nothing is saved (no folder), which is fine for short runs. For long
  runs, set a folder: the run can then be continued with
  [`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
  after an error, a crash or an interruption. See
  [`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md)
  for what is saved and which settings may change when continuing.

- retry:

  Settings for retrying failed calls, created with
  [`retry_options()`](https://tima97.github.io/llmsim/reference/retry_options.md).
  Default
  [`retry_options()`](https://tima97.github.io/llmsim/reference/retry_options.md):
  up to 3 retries for temporary problems (rate limits, timeouts, server
  errors), waiting 5, 10 and 20 seconds.

- max_text_length:

  The longest factor level or system prompt, in characters, that is
  stored as full text in the result: a whole number. Default `20`.
  `NULL` or `0` turns this off, so all levels and system prompts are
  stored as full text.

  Factor levels and system prompts can be long, e.g. a paragraph of
  example text. Storing such text in every row makes results large. So
  if any level of a factor is longer than `max_text_length`, all levels
  of that factor are replaced by short labels in the result
  ("slimming"); the same applies to the system prompts.

  **Labels.** If you named the factor levels, the names are used, e.g.
  `factors = list(example = c(none = "", long = "Example: ..."))` gives
  the labels `none` and `long`. Otherwise the labels are the factor name
  plus a number, e.g. `example_1`, `example_2`. System prompts work the
  same way: `system_prompt = c(neutral = "", expert = "You are ...")`
  gives `neutral` and `expert`, unnamed ones `system_prompt_1`,
  `system_prompt_2`, ... . The table of labels and full texts is stored
  in `result$metadata$factor_mappings` (system prompts under
  `system_prompt`).

- verbose:

  `TRUE` or `FALSE`. With `TRUE` (default), a progress bar with the
  estimated remaining time and short status messages are shown. With
  `FALSE`, these are hidden; warnings still appear.

- show_errors:

  `TRUE` or `FALSE`. With `TRUE`, a message is printed for each call
  that fails, as soon as it fails. Default `FALSE`: failures are only
  recorded in the `failure_reason` column, and one warning at the end of
  the run sums them up.

- ellmer_params:

  Model settings, as a named list, e.g.
  `list(temperature = 0.7, max_tokens = 200)`. Default `NULL`, which
  keeps each model's own defaults.

  **Common settings.** `temperature` controls how random the answers
  are: `0` gives nearly the same answer every time, higher values give
  more varied answers. `max_tokens` limits the length of the answer. All
  arguments of
  [`ellmer::params()`](https://ellmer.tidyverse.org/reference/params.html)
  can be used, e.g. `top_p`, `top_k`, `stop_sequences` or
  `reasoning_effort`.

  **Provider support.** Which settings a provider accepts depends on the
  installed 'ellmer' version; a setting the provider does not support is
  dropped by 'ellmer' with a warning (e.g. `top_k` for OpenAI).

  **Other names.** They are sent to the provider unchanged, as extra
  fields of the request. A name that looks like a typo of a known
  setting (e.g. `tempreature`) gives a warning.

  **Settings per model.** Add a list named exactly like the model in the
  design:
  `list(temperature = 0.7, "llama3.1:8b" = list(temperature = 0.2))`.
  Here `llama3.1:8b` runs with temperature 0.2 and all other models with
  0.7. Entries that are not lists apply to all models; a model's own
  list overrides them. If a model is written with a provider in the
  design, e.g. `"ollama/llama3.1:8b"`, use that full name here too; a
  name that matches no model gives an error.

  **Temperature and seed.** `temperature` must be a single number. It is
  recorded in the `temperature` result column (`NA` when not set). A
  `seed` given here is not used, because each call gets its own seed
  (see `seeds`).

- delay:

  A pause between two calls, in seconds: a number of 0 or more. Default
  `0` (no pause). The pause applies across all models. Use it to stay
  below a provider's rate limit (the maximum number of requests allowed
  per minute), e.g. `delay = 1`.

- track_energy:

  Whether to measure the electricity used by the run: `"auto"`
  (default), `"on"` or `"off"`. Measuring needs the Python package
  `codecarbon`, which R uses through the `reticulate` package.

  - `"auto"`: measure only if at least one model runs on your own
    computer or local network, e.g. with Ollama or LM Studio, or with a
    `host_url` on `localhost` or a private network. Cloud providers are
    not measured, because their computers are out of reach.

  - `"on"`: always measure. For cloud providers this covers only your
    own computer, not the provider's servers.

  - `"off"`: never measure. Use this when you do not need energy values.

  If `codecarbon` is not available or fails to start, the run continues
  without measuring and the energy values are `NA`; with `"on"` you also
  get a warning. See the section "Energy measurement" for how the values
  are measured.

- strip_items:

  `TRUE` or `FALSE`. With `TRUE`, the item texts are not stored in the
  result. Default `FALSE` (the texts are stored).

  Use this when the items are confidential or copyrighted and must not
  end up in a saved result, an `.rds` file or a
  [`archive_simulation()`](https://tima97.github.io/llmsim/reference/archive_simulation.md)
  archive. The `item_id` column (the number of each item) stays, so
  results can still be matched to the items. For a result you already
  have, use
  [`remove_items()`](https://tima97.github.io/llmsim/reference/remove_items.md).
  See the section "Leaving out the item texts" for what this means for
  later analyses.

- call_order:

  The order in which the calls are run:

  - `"grid"` (default): the order of the design. Models run one after
    another, and all iterations of a condition run back to back.

  - `"random_within_model"`: models run one after another, but the calls
    of each model are shuffled. Recommended for models on your own
    computer (Ollama, LM Studio), where switching between models is
    slow.

  - `"random"`: all calls are shuffled. Recommended for cloud providers.

  **Why shuffle?** Computational costs can change slowly during a run,
  e.g. server load, rate limits or a provider updating its model. In a
  fixed order such changes can line up with particular conditions and
  look like an effect of the condition. Shuffling spreads them across
  all conditions.

  **Reproducible order.** The order is derived from the seeds, so it is
  the same when a run is repeated, and a continued run keeps it. Results
  are always returned in the order of the design. The order in which the
  calls actually ran is stored in `result$metadata$run_order`, and the
  start time of each call in the `iteration_start_time` column.

- ...:

  Further arguments for the ellmer function that connects to the
  provider (e.g.
  [`ellmer::chat_openai()`](https://ellmer.tidyverse.org/reference/chat_openai.html)).
  Use them for provider-specific options, e.g. `credentials` for an API
  key or `api_args` for extra fields of the request.

  `model`, `system_prompt`, `base_url`, `params` and `name` cannot be
  given here, because they come from the design, `host_url` and
  `ellmer_params`. Arguments whose name points to a secret (containing
  e.g. "key", "token", "password", "header" or "auth") are never stored
  with the result; other arguments are stored, because they can change
  the answers.

## Value

A `sim_result` object: a list with the parts `data` and `metadata`.
Print it for an overview, use
[`summary()`](https://rdrr.io/r/base/summary.html) for statistics, and
`result$rating` (or any other column name) to get one column.

**`data`** is a data frame with one row per call. Rows are in the order
of the design. Columns:

- `model`, `system_prompt`, one column per factor, `iteration` (1, 2,
  ...) and `item_id` (the position of the item in `items`, not its
  text): which call this row belongs to. `model`, `system_prompt` and
  the factor columns are R factors whose levels follow the order of the
  design (the order in which you gave the models, system prompts and
  factor levels), so tables and plots keep that order. A factor whose
  levels are all numbers (e.g. `c(5, 7, 9)`) stays numeric. To use
  another order, set it with e.g.
  `result$data$model <- factor(result$data$model, levels = c(...))`.

- `condition_id`: the row number of the condition in `design$design`.

- `temperature`: the temperature used (`NA` when not set).

- `number_of_retries`: how many retries the call needed.

- `iteration_start_time`: when the call started.

- `duration_ms`: how long the call took, in milliseconds.

- `tokens_in`, `tokens_out`: tokens sent to and received from the model.
  Tokens are the word pieces that models read and write.

- `cost_usd`: the cost in US dollars, where ellmer knows the price.

- `energy_kwh_share`: estimated energy of the call in kilowatt hours
  (see the section "Energy measurement").

- `failure_reason`: `NA` for successful calls; otherwise the error.
  Answers that did not fit their type, their enum, or a declared
  `value_range` are reported here as well, with the rejected value.

- `failure_response`: the model's complete answer, unparsed (all fields
  together, e.g. `{"rating": 12}` or broken JSON; at most 10,000
  characters), for calls whose answer could not be used, i.e. where
  `failure_reason` is set (including answers rejected by a
  `value_range`). It shows what the model actually answered. `NA` for
  successful calls (their answer is in the response columns, e.g.
  `rating`) and when no answer arrived (e.g. the server was
  unreachable).

- `seed`: the seed of the call (`NA` where the provider ignores seeds).

- one column per field of `response_schema`, e.g. `rating`.

**`metadata`** is a list with the settings of the run (values passed
through `...` are left out of the stored function call), a fingerprint
of these settings, the full list of calls (the conditions with their
iterations), the seeds, the run order, the address of each model, the
measured energy blocks, start and end time, the versions of R, llmsim
and ellmer, information about the R session, and the labels of slimmed
factor levels.

## Details

The design lists every *condition*: one combination of model, system
prompt, item and factor levels. `llm_simulation()` sends each condition
to its model `iterations` times. Every one of these requests ("calls")
gives one row in the result, with the model's answer and information
about the call, such as its duration, the number of tokens, the cost and
any error.

Long runs can save their progress to disk and continue after a crash or
an interruption (see `checkpoint`). Calls that fail are recorded, not
dropped, so the result always has one row per planned call.

## Checking the models

Before the first call, a chat is created once for every model that still
has calls to run. For Ollama and LM Studio, 'ellmer' then checks that
the server is running and the model is installed. A model that cannot be
used stops the run at once with an error naming it, so a misspelled
third model does not wait until the first two have run.

Cloud providers (e.g. OpenAI, Anthropic) are not contacted when a chat
is created, so a missing API key or an unknown model name only shows at
the first call. If no API key is found (e.g. `OPENAI_API_KEY` is not set
and no `credentials` are given), the run stops at that call. If the
first call of a model is rejected with HTTP status 401 (wrong key), 403
(no access) or 404 (unknown model or address), the run stops there too.
Calls made before are saved when a checkpoint folder is set; after
fixing a key, continue with
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md).
An account without credit (HTTP 402, or HTTP 429 with the error code
`insufficient_quota`, as OpenAI reports it) stops the run at any call,
without retries; after adding credit, continue the same way. Other
failures, and any other failure after a model's first call, do not stop
the run; they are recorded in `failure_reason`.

## Prompt templates

Prompt templates use `{{placeholder}}` markers. The placeholder
`{{item}}` is filled with each item of the design, `{{model}}` and
`{{system_prompt}}` with the model name and system prompt of the
condition. Every other placeholder needs a factor of the same name in
[`create_design()`](https://tima97.github.io/llmsim/reference/create_design.md).

## Energy measurement

Measuring a single call would slow the run down: `codecarbon` needs
about 1.5 seconds per measurement, plus a few seconds to start and stop.
So energy is measured for blocks of consecutive calls. A block ends:

- at each checkpoint save, i.e. every `interval` calls of
  [`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md)
  (also when no checkpoint folder is set),

- when the next call uses another model (with `call_order = "grid"` or
  `"random_within_model"`), so blocks at a model change can be shorter,

- when the run ends or stops.

**Measured values.** The blocks are stored in
`result$metadata$energy_blocks`, with the model, the calls covered, the
duration in seconds and `energy_kwh`. These are the actual measurements.

**Estimated values.** The column `energy_kwh_share` gives each call a
share of its block's energy, in proportion to how long the call took.
The shares add up to the measured blocks, so totals per model are exact.
Values per condition, item or call within a model are estimates. With
`call_order = "random"`, a block can contain several models (shown as
model `"mixed"`), so totals per model are estimates as well.

## Leaving out the item texts

With `strip_items = TRUE`, the item texts are removed from the stored
settings of the result, and the number of items is kept in
`result$metadata$n_items`.

**Analyses.** Everything that only needs `item_id` still works, e.g.
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
with `by = "item_id"`. Functions that need the texts, such as
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
with its default matching,
[`extend_simulation()`](https://tima97.github.io/llmsim/reference/extend_simulation.md)
and
[`replicate_simulation()`](https://tima97.github.io/llmsim/reference/replicate_simulation.md),
need the items given again through their `items` argument.

**Checkpoints.** A checkpoint written during the run still contains the
items, so
[`continue_simulation()`](https://tima97.github.io/llmsim/reference/continue_simulation.md)
works with it. The setting is stored with the checkpoint, so a continued
run also leaves the texts out of its result.

**Fingerprint of the settings.** The stored fingerprint
(`call_args_hash`) is computed from the settings with the item texts. It
identifies the run, not the stored object. Computing it again from a
result without item texts gives a different value; this is expected and
not an error.

## Examples

``` r
if (FALSE) { # \dontrun{
design <- create_design(
  prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
  items = c("Item A", "Item B", "Item C"),
  models = c("llama3.1:8b", "gemma3:4b"),
  system_prompt = "You are a helpful rater.",
  factors = list(style = c("formal", "casual"))
)
result <- llm_simulation(design, iterations = 2, provider = "ollama",
    response_schema = ellmer::type_object(rating = ellmer::type_integer()))
} # }
```
