#' Warn on ... arguments that look like typos of llm_simulation() parameters
#'
#' `llm_simulation()` accepts `...` so that provider-specific options can be
#' forwarded to `ellmer`. A mistyped `llm_simulation()` argument (e.g.
#' `n_iter` instead of `iterations`) would otherwise be silently swallowed by
#' `...`. This helper warns when a named `...` argument is a close edit
#' (Levenshtein distance <= 2) of a real parameter name.
#'
#' @param dots The `list(...)` of extra arguments.
#' @param known_params Character vector of real parameter names.
#'
#' @noRd
._check_dots <- function(dots, known_params) {
  dot_names <- names(dots)
  if (is.null(dot_names)) {
    return(invisible(NULL))  # positional ... -> pass through untouched
  }
  dot_names <- dot_names[!is.na(dot_names) & dot_names != ""]
  for (dn in dot_names) {
    if (dn %in% known_params) next
    dists <- vapply(
      known_params,
      function(kp) as.integer(utils::adist(dn, kp, fixed = TRUE)),
      integer(1)
    )
    best <- which.min(dists)
    if (dists[best] > 0 && dists[best] <= 2L) {
      warning(sprintf(
        "'%s' is not an argument of llm_simulation() but closely matches '%s'. ",
        dn, known_params[best]
      ), "Did you mean '", known_params[best], "'?", call. = FALSE)
    }
  }
  invisible(NULL)
}

#' Replace the values of `...` arguments in a stored call
#'
#' Arguments passed through `...` are forwarded to `ellmer::chat()` and often
#' carry credentials (API keys, authentication headers). The stored call keeps their
#' names but replaces each value with the string `"<not stored>"`, so a saved
#' result or simulation archive never contains them.
#'
#' @param call A call object, as returned by [match.call()].
#' @param known_params Character vector of the function's named parameters.
#'
#' @return The modified call.
#'
#' @noRd
._redact_dots_in_call <- function(call, known_params) {
  arg_names <- names(call)
  if (is.null(arg_names)) return(call)
  for (i in seq_along(call)[-1]) {
    if (!(arg_names[i] %in% known_params)) {
      call[[i]] <- "<not stored>"
    }
  }
  call
}

#' Run an LLM simulation study
#'
#' Sends every prompt of a study design to the language models and collects
#' their answers. Describe your study first with [create_design()], then pass
#' the design to this function.
#'
#' The design lists every *condition*: one combination of model, system
#' prompt, item and factor levels. `llm_simulation()` sends each condition to
#' its model `iterations` times. Every one of these requests ("calls") gives
#' one row in the result, with the model's answer and information about the
#' call, such as its duration, the number of tokens, the cost and any error.
#'
#' Long runs can save their progress to disk and continue after a crash or an
#' interruption (see `checkpoint`). Calls that fail are recorded, not
#' dropped, so the result always has one row per planned call.
#'
#' @param design The study design, created with [create_design()]. It holds
#'   the prompt template, the items, the models, the system prompts and the
#'   factors.
#' @param iterations How often each condition is sent to its model: a whole
#'   number of at least 1. One iteration is one repetition of exactly the
#'   same prompt. Language models answer with some randomness, so several
#'   iterations show how much the answers vary.
#'
#'   The run makes (number of conditions) x `iterations` calls. For example,
#'   a design with 12 conditions and `iterations = 5` makes 60 calls.
#' @param provider The service that runs the models, e.g. `"ollama"`,
#'   `"lmstudio"`, `"openai"`, `"anthropic"`, `"google_gemini"`, `"groq"` or
#'   `"openrouter"`. Any provider name known to `ellmer::chat()` works.
#'   Default `"ollama"`.
#'
#'   **Your own server.** If you run models on a server that offers the
#'   OpenAI interface (vLLM, SGLang, a university service, ...), use
#'   `provider = "openai_compatible"` together with the server's address in
#'   `host_url`, e.g. `host_url = "http://my-server:8000/v1"`. For LM
#'   Studio, `provider = "lmstudio"` uses `ellmer::chat_lmstudio()`: give
#'   the address with or without a trailing `/v1`, both work. Before each
#'   call, 'ellmer' checks that LM Studio is running and that the model is
#'   available there; if not, the run stops with 'ellmer's message.
#'
#'   **Models from different providers in one design.** Put the provider in
#'   front of the model name, separated by `/`:
#'   `models = c("ollama/llama3.1:8b", "openai/gpt-4.1-nano")`. A model
#'   without such a prefix uses `provider`.
#'
#'   **Model names that contain a `/`.** OpenRouter, LM Studio and similar
#'   services name models after their maker, e.g. `"openai/gpt-oss-20b"`.
#'   If `provider` is one of these services (`"openrouter"`, `"lmstudio"`,
#'   `"openai_compatible"`, `"vllm"`, ...), such names are used as they are:
#'   `"openai/gpt-oss-20b"` then means "this model on your LM Studio", not
#'   "a model at OpenAI". To combine such a service with other providers,
#'   add the service name in front:
#'   `models = c("ollama/llama3.1:8b", "openrouter/openai/gpt-4o-mini")`.
#' @param host_url The web address (URL) of the server that runs the models,
#'   as text. Default `NULL`, which uses the provider's usual address:
#'   - `"ollama"`: the environment variable `OLLAMA_BASE_URL` if it is set,
#'     otherwise `"http://localhost:11434"`.
#'   - `"lmstudio"`: the environment variable `LMSTUDIO_BASE_URL` if it is
#'     set, otherwise `"http://localhost:1234"`.
#'   - Cloud providers (OpenAI, Anthropic, ...): the provider's official
#'     address, which ellmer knows.
#'
#'   **One address for all models.** A single URL, e.g.
#'   `host_url = "http://gpu-server:11434"`, applies to all models that use
#'   `provider`. Models with another provider in front of their name (e.g.
#'   `"openai/gpt-4.1-nano"` in an Ollama design) keep that provider's own
#'   address.
#'
#'   **Your own server.** With `provider = "openai_compatible"` a URL is
#'   required. It must point to the base of the server's interface, which
#'   usually ends in `/v1`, e.g. `"http://my-server:8000/v1"`.
#'
#'   **A different address per model.** Pass a vector whose names are the
#'   model names:
#'   `c("ollama/llama3.1:8b" = "http://gpu-server:11434",
#'   "lmstudio/qwen/qwen3-8b" = "http://localhost:1234")`.
#'   Models that are not listed use their provider's usual address.
#'
#'   The address used for each model is stored in
#'   `result$metadata$endpoints`. For Ollama servers this table also records
#'   the exact model version (digest), the model size, its quantization
#'   (how strongly the model was compressed) and the Ollama version
#'   (`server_version`).
#' @param response_schema The form the model's answer must take, built with
#'   ellmer's `type_*()` functions. Default `NULL`, which asks for a single
#'   whole-number rating and gives a warning.
#'
#'   The models are asked for "structured output": instead of free text,
#'   they fill in fields that you define. You describe the fields as an
#'   object, e.g.
#'   `ellmer::type_object(rating = ellmer::type_integer("Rating from 1 to 5"))`.
#'   The text inside `type_integer()` tells the model what the field means.
#'
#'   **Result columns.** Each field becomes a column of the result, with a
#'   matching type: `type_integer()` gives whole numbers, `type_number()`
#'   decimal numbers, `type_boolean()` `TRUE`/`FALSE`, and `type_string()` or
#'   `type_enum()` text. Lists (`type_array()`) and nested objects are stored
#'   as JSON text, e.g. `["a","b"]`.
#'
#'   **Answers that do not fit.** If a value cannot be converted to its type
#'   (e.g. `"seven"` for a whole number), it is stored as `NA` and the
#'   `failure_reason` column says why.
#'
#'   **Field names.** They must differ from the built-in result columns
#'   (see the Value section) and from your factor names.
#' @param value_range Which numeric answers are valid, as a named list with
#'   one `c(minimum, maximum)` entry per field of `response_schema`, e.g.
#'   `list(rating = c(1, 9), confidence = c(0, NA))`. Default `NULL`: no
#'   check. Both bounds are part of the valid range (for `c(1, 9)`, both
#'   1 and 9 are valid answers); `NA` leaves one end open, so `c(0, NA)`
#'   means "at least 0".
#'
#'   **Only numbers.** Entries are allowed only for fields declared with
#'   `ellmer::type_integer()` or `ellmer::type_number()`. To restrict text
#'   answers to a set of words, use `ellmer::type_enum()` in the schema.
#'
#'   **Answers outside the range** are not used in the analyses: the value
#'   becomes `NA`, `failure_reason` says what the model answered and why it
#'   was rejected (e.g. `Field 'rating': 12 is outside the value range 1 to
#'   9`), and `failure_response` keeps the model's answer, as for other invalid
#'   answers. The other fields of the same call are kept. There are no
#'   retries: with the same seed a retry would usually give the same answer
#'   again, and a new seed would break reproducibility.
#'
#'   **Tip.** The range is only checked after the answer arrives; the model
#'   is not told about it. State the range in the prompt or in the field
#'   description as well (e.g. `type_integer("Rating from 1 to 9")`).
#'   With `verbose = TRUE` (default), a message before the first call names
#'   every bound that appears neither in the prompt (template, factor
#'   levels, system prompts) nor in the field description; the run goes on.
#'   This is a plain search for the number: a bound written as a word
#'   (`"nine"`) is not found, and the number used elsewhere (`"9 words"`)
#'   counts as stated.
#'   To check a result you already have, use [apply_value_range()].
#' @param seeds The random seeds, as a vector of whole numbers with one seed
#'   per call. Default `NULL`, which draws them for you.
#'
#'   A seed is a number that fixes the model's random choices. The same
#'   prompt sent with the same seed to the same model should give the same
#'   answer, so seeds make a run repeatable.
#'
#'   **Drawn seeds.** With `seeds = NULL`, different seeds between 1 and
#'   1,000,000,000 are drawn with R's random number generator. Call
#'   [set.seed()] before the run to make this draw repeatable.
#'
#'   **Your own seeds.** Give exactly one seed per call, i.e. (number of
#'   conditions) x `iterations` seeds. They are used in the order of the
#'   rows of `design$design`, with all iterations of a condition next to
#'   each other.
#'
#'   **Repeating a run.** The seeds used are always stored in
#'   `result$metadata$seeds`. Pass them back through `seeds`, or use
#'   `replicate_simulation(seeds = "same")`.
#'
#'   **Limits.** Only some providers use seeds (e.g. Ollama,
#'   OpenAI-compatible servers, Gemini). Others ignore them (e.g. OpenAI,
#'   Anthropic): their calls are sent without a seed, their `seed` column is
#'   `NA`, and you get a warning. Even with a seed, answers can differ
#'   between computers, software versions and model updates.
#' @param checkpoint Settings for saving progress during the run, created
#'   with [checkpoint_options()], e.g.
#'   `checkpoint = checkpoint_options(dir = "checkpoints/study1")`. Default
#'   `checkpoint_options()`: nothing is saved (no folder), which is fine for
#'   short runs. For long runs, set a folder: the run can then be continued
#'   with [continue_simulation()] after an error, a crash or an
#'   interruption. See [checkpoint_options()] for what is saved and which
#'   settings may change when continuing.
#' @param retry Settings for retrying failed calls, created with
#'   [retry_options()]. Default `retry_options()`: up to 3 retries for
#'   temporary problems (rate limits, timeouts, server errors), waiting 5,
#'   10 and 20 seconds.
#' @param max_text_length The longest factor level or system prompt, in
#'   characters, that is stored as full text in the result: a whole number.
#'   Default `20`. `NULL` or `0` turns this off, so all levels and system
#'   prompts are stored as full text.
#'
#'   Factor levels and system prompts can be long, e.g. a paragraph of
#'   example text. Storing such text in every row makes results large. So
#'   if any level of a factor is longer than `max_text_length`, all levels
#'   of that factor are replaced by short labels in the result
#'   ("slimming"); the same applies to the system prompts.
#'
#'   **Labels.** If you named the factor levels, the names are used, e.g.
#'   `factors = list(example = c(none = "", long = "Example: ..."))` gives
#'   the labels `none` and `long`. Otherwise the labels are the factor name
#'   plus a number, e.g. `example_1`, `example_2`. System prompts work the
#'   same way: `system_prompt = c(neutral = "", expert = "You are ...")`
#'   gives `neutral` and `expert`, unnamed ones `system_prompt_1`,
#'   `system_prompt_2`, ... . The table of labels and full texts is stored
#'   in `result$metadata$factor_mappings` (system prompts under
#'   `system_prompt`).
#' @param verbose `TRUE` or `FALSE`. With `TRUE` (default), a progress bar
#'   with the estimated remaining time and short status messages are shown.
#'   With `FALSE`, these are hidden; warnings still appear.
#' @param show_errors `TRUE` or `FALSE`. With `TRUE`, a message is printed
#'   for each call that fails, as soon as it fails. Default `FALSE`: failures
#'   are only recorded in the `failure_reason` column, and one warning at the
#'   end of the run sums them up.
#' @param ellmer_params Model settings, as a named list, e.g.
#'   `list(temperature = 0.7, max_tokens = 200)`. Default `NULL`, which keeps
#'   each model's own defaults.
#'
#'   **Common settings.** `temperature` controls how random the answers are:
#'   `0` gives nearly the same answer every time, higher values give more
#'   varied answers. `max_tokens` limits the length of the answer. All
#'   arguments of [ellmer::params()] can be used, e.g. `top_p`, `top_k`,
#'   `stop_sequences` or `reasoning_effort`.
#'
#'   **Provider support.** Which settings a provider accepts depends on the
#'   installed 'ellmer' version; a setting the provider does not support is
#'   dropped by 'ellmer' with a warning (e.g. `top_k` for OpenAI).
#'
#'   **Other names.** They are sent to the provider unchanged, as extra
#'   fields of the request. A name that looks like a typo of a known setting
#'   (e.g. `tempreature`) gives a warning.
#'
#'   **Settings per model.** Add a list named exactly like the model in the
#'   design: `list(temperature = 0.7, "llama3.1:8b" = list(temperature = 0.2))`.
#'   Here `llama3.1:8b` runs with temperature 0.2 and all other models with
#'   0.7. Entries that are not lists apply to all models; a model's own list
#'   overrides them. If a model is written with a provider in the design,
#'   e.g. `"ollama/llama3.1:8b"`, use that full name here too; a name that
#'   matches no model gives an error.
#'
#'   **Temperature and seed.** `temperature` must be a single number. It is
#'   recorded in the `temperature` result column (`NA` when not set). A
#'   `seed` given here is not used, because each call gets its own seed (see
#'   `seeds`).
#' @param delay A pause between two calls, in seconds: a number of 0 or
#'   more. Default `0` (no pause). The pause applies across all models. Use
#'   it to stay below a provider's rate limit (the maximum number of requests
#'   allowed per minute), e.g. `delay = 1`.
#' @param track_energy Whether to measure the electricity used by the run:
#'   `"auto"` (default), `"on"` or `"off"`. Measuring needs the Python
#'   package `codecarbon`, which R uses through the `reticulate` package.
#'   - `"auto"`: measure only if at least one model runs on your own
#'     computer or local network, e.g. with Ollama or LM Studio, or with a
#'     `host_url` on `localhost` or a private network. Cloud providers are
#'     not measured, because their computers are out of reach.
#'   - `"on"`: always measure. For cloud providers this covers only your own
#'     computer, not the provider's servers.
#'   - `"off"`: never measure. Use this when you do not need energy values.
#'
#'   If `codecarbon` is not available or fails to start, the run continues
#'   without measuring and the energy values are `NA`; with `"on"` you also
#'   get a warning. See the section "Energy measurement" for how the values
#'   are measured.
#' @param strip_items `TRUE` or `FALSE`. With `TRUE`, the item texts are not
#'   stored in the result. Default `FALSE` (the texts are stored).
#'
#'   Use this when the items are confidential or copyrighted and must not end
#'   up in a saved result, an `.rds` file or a [archive_simulation()] archive. The
#'   `item_id` column (the number of each item) stays, so results can still
#'   be matched to the items. For a result you already have, use
#'   [remove_items()]. See the section "Leaving out the item texts" for what
#'   this means for later analyses.
#' @param call_order The order in which the calls are run:
#'   - `"grid"` (default): the order of the design. Models run one after
#'     another, and all iterations of a condition run back to back.
#'   - `"random_within_model"`: models run one after another, but the calls
#'     of each model are shuffled. Recommended for models on your own
#'     computer (Ollama, LM Studio), where switching between models is slow.
#'   - `"random"`: all calls are shuffled. Recommended for cloud providers.
#'
#'   **Why shuffle?** Computational costs can change slowly during a run, e.g. server
#'   load, rate limits or a provider updating its model. In a fixed order
#'   such changes can line up with particular conditions and look like an
#'   effect of the condition. Shuffling spreads them across all conditions.
#'
#'   **Reproducible order.** The order is derived from the seeds, so it is
#'   the same when a run is repeated, and a continued run keeps it. Results
#'   are always returned in the order of the design. The order in which the
#'   calls actually ran is stored in `result$metadata$run_order`, and the
#'   start time of each call in the `iteration_start_time` column.
#' @param ... Further arguments for the ellmer function that connects to the
#'   provider (e.g. [ellmer::chat_openai()]). Use them for provider-specific
#'   options, e.g. `credentials` for an API key or `api_args` for extra
#'   fields of the request.
#'
#'   `model`, `system_prompt`, `base_url`, `params` and `name` cannot be
#'   given here, because they come from the design, `host_url` and
#'   `ellmer_params`. Arguments whose name points to a secret (containing
#'   e.g. "key", "token", "password", "header" or "auth") are never stored
#'   with the result; other arguments are stored, because they can change
#'   the answers.
#'
#' @return A `sim_result` object: a list with the parts `data` and
#'   `metadata`. Print it for an overview, use [summary()] for statistics,
#'   and `result$rating` (or any other column name) to get one column.
#'
#'   **`data`** is a data frame with one row per call. Rows are in the order
#'   of the design. Columns:
#'   - `model`, `system_prompt`, one column per factor, `iteration` (1, 2,
#'     ...) and `item_id` (the position of the item in `items`, not its
#'     text): which call this row belongs to. `model`, `system_prompt` and
#'     the factor columns are R factors whose levels follow the order of
#'     the design (the order in which you gave the models, system prompts
#'     and factor levels), so tables and plots keep that order. A factor
#'     whose levels are all numbers (e.g. `c(5, 7, 9)`) stays numeric. To
#'     use another order, set it with e.g.
#'     `result$data$model <- factor(result$data$model, levels = c(...))`.
#'   - `condition_id`: the row number of the condition in `design$design`.
#'   - `temperature`: the temperature used (`NA` when not set).
#'   - `number_of_retries`: how many retries the call needed.
#'   - `iteration_start_time`: when the call started.
#'   - `duration_ms`: how long the call took, in milliseconds.
#'   - `tokens_in`, `tokens_out`: tokens sent to and received from the model.
#'     Tokens are the word pieces that models read and write.
#'   - `cost_usd`: the cost in US dollars, where ellmer knows the price.
#'   - `energy_kwh_share`: estimated energy of the call in kilowatt hours
#'     (see the section "Energy measurement").
#'   - `failure_reason`: `NA` for successful calls; otherwise the error.
#'     Answers that did not fit their type, their enum, or a declared
#'     `value_range` are reported here as well, with the rejected value.
#'   - `failure_response`: the model's complete answer, unparsed (all
#'     fields together, e.g. `{"rating": 12}` or broken JSON; at most
#'     10,000 characters), for calls whose answer could not be used, i.e.
#'     where `failure_reason` is set (including answers rejected by a
#'     `value_range`). It shows what the model actually answered. `NA` for
#'     successful calls (their answer is in the response columns, e.g.
#'     `rating`) and when no answer arrived (e.g. the server was
#'     unreachable).
#'   - `seed`: the seed of the call (`NA` where the provider ignores seeds).
#'   - one column per field of `response_schema`, e.g. `rating`.
#'
#'   **`metadata`** is a list with the settings of the run (values passed
#'   through `...` are left out of the stored function call), a fingerprint
#'   of these settings, the full list of calls (the conditions with their
#'   iterations), the seeds, the run order, the address of each model, the
#'   measured energy blocks, start and end time, the versions of R, llmsim
#'   and ellmer, information about the R session, and the labels of slimmed
#'   factor levels.
#'
#' @section Checking the models:
#' Before the first call, a chat is created once for every model that still
#' has calls to run. For Ollama and LM Studio, 'ellmer' then checks that the
#' server is running and the model is installed. A model that cannot be
#' used stops the run at once with an error naming it, so a misspelled
#' third model does not wait until the first two have run.
#'
#' Cloud providers (e.g. OpenAI, Anthropic) are not contacted when a chat is
#' created, so a missing API key or an unknown model name only shows at the
#' first call. If no API key is found (e.g. `OPENAI_API_KEY` is not set and
#' no `credentials` are given), the run stops at that call. If the first
#' call of a model is rejected with HTTP status 401 (wrong key), 403 (no
#' access) or 404 (unknown model or address), the run stops there too. Calls made before are saved when a
#' checkpoint folder is set; after fixing a key, continue with
#' [continue_simulation()]. An account without credit (HTTP 402, or HTTP
#' 429 with the error code `insufficient_quota`, as OpenAI reports it) stops
#' the run at any call, without retries; after adding credit, continue the
#' same way. Other failures, and any other failure after a model's first
#' call, do not stop the run; they are recorded in `failure_reason`.
#'
#' @section Prompt templates:
#' Prompt templates use `{{placeholder}}` markers. The placeholder
#' `{{item}}` is filled with each item of the design, `{{model}}` and
#' `{{system_prompt}}` with the model name and system prompt of the
#' condition. Every other placeholder needs a factor of the same name in
#' [create_design()].
#'
#' @section Energy measurement:
#' Measuring a single call would slow the run down: `codecarbon` needs about
#' 1.5 seconds per measurement, plus a few seconds to start and stop. So
#' energy is measured for blocks of consecutive calls. A block ends:
#' - at each checkpoint save, i.e. every `interval` calls of
#'   [checkpoint_options()] (also when no checkpoint folder is set),
#' - when the next call uses another model (with `call_order = "grid"` or
#'   `"random_within_model"`), so blocks at a model change can be shorter,
#' - when the run ends or stops.
#'
#' **Measured values.** The blocks are stored in
#' `result$metadata$energy_blocks`, with the model, the calls covered, the
#' duration in seconds and `energy_kwh`. These are the actual measurements.
#'
#' **Estimated values.** The column `energy_kwh_share` gives each call a
#' share of its block's energy, in proportion to how long the call took.
#' The shares add up to the measured blocks, so totals per model are exact.
#' Values per condition, item or call within a model are estimates. With
#' `call_order = "random"`, a block can contain several models (shown as
#' model `"mixed"`), so totals per model are estimates as well.
#'
#' @section Leaving out the item texts:
#' With `strip_items = TRUE`, the item texts are removed from the stored
#' settings of the result, and the number of items is kept in
#' `result$metadata$n_items`.
#'
#' **Analyses.** Everything that only needs `item_id` still works, e.g.
#' [join_criterion()] with `by = "item_id"`. Functions that need the texts,
#' such as [join_criterion()] with its default matching,
#' [extend_simulation()] and [replicate_simulation()], need the items given
#' again through their `items` argument.
#'
#' **Checkpoints.** A checkpoint written during the run still contains the
#' items, so [continue_simulation()] works with it. The setting is stored
#' with the checkpoint, so a continued run also leaves the texts out of its
#' result.
#'
#' **Fingerprint of the settings.** The stored fingerprint
#' (`call_args_hash`) is computed from the settings with the item texts. It
#' identifies the run, not the stored object. Computing it again from a
#' result without item texts gives a different value; this is expected and
#' not an error.
#'
#' @examples
#' \dontrun{
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
#'   items = c("Item A", "Item B", "Item C"),
#'   models = c("llama3.1:8b", "gemma3:4b"),
#'   system_prompt = "You are a helpful rater.",
#'   factors = list(style = c("formal", "casual"))
#' )
#' result <- llm_simulation(design, iterations = 2, provider = "ollama",
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#' }
#'
#' @export
llm_simulation <- function(design,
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
                           ...) {

  # Validate design object
  if (!inherits(design, "sim_design")) {
    stop("design must be a sim_design object created by create_design().", call. = FALSE)
  }

  # Validate max_text_length: NULL (or 0) disables factor-level slimming,
  # otherwise it must be a single non-negative integer (integer-valued
  # doubles like 20 are accepted; assertInt enforces length 1).
  if (!is.null(max_text_length)) {
    checkmate::assertInt(max_text_length, lower = 0,
                         .var.name = "max_text_length")
  }

  # Entry validation for run-control arguments. Without these, invalid
  # values fail mid-run with cryptic errors or are silently accepted.
  # The checkpoint and retry settings are unpacked into the names under
  # which they are stored in call_args and enter the checkpoint hash.
  ._check_options(checkpoint, "checkpoint_options")
  ._check_options(retry, "retry_options")
  checkpoint_dir      <- checkpoint$dir
  checkpoint_interval <- checkpoint$interval
  cleanup_on_success  <- checkpoint$cleanup
  max_retries         <- retry$max_retries
  backoff_base        <- retry$backoff_base
  backoff_max         <- retry$backoff_max
  checkmate::assertFlag(verbose, .var.name = "verbose")
  checkmate::assertFlag(show_errors, .var.name = "show_errors")
  checkmate::assertChoice(track_energy, c("auto", "on", "off"),
                          .var.name = "track_energy")
  checkmate::assertFlag(strip_items, .var.name = "strip_items")
  checkmate::assertChoice(call_order, c("grid", "random_within_model", "random"),
                          .var.name = "call_order")

  # Guard against typos of llm_simulation() arguments being swallowed by ...
  dots <- list(...)
  ._stop_on_replaced_args(names(dots))
  # These ellmer::chat() arguments are set by llm_simulation() itself
  managed <- intersect(names(dots), c("params", "system_prompt", "base_url",
                                      "model", "name"))
  if (length(managed) > 0) {
    stop("Argument(s) ", paste(managed, collapse = ", "), " cannot be passed through ",
         "...: llmsim sets them itself (use ellmer_params, the design's ",
         "system_prompt, host_url and models).", call. = FALSE)
  }
  known_params <- setdiff(names(formals(llm_simulation)), "...")
  ._check_dots(dots, known_params)

  # Extract design parameters
  prompt      <- design$metadata$prompt
  items       <- design$metadata$items
  factors     <- design$metadata$factors
  factor_labels <- design$metadata$factor_labels

  # Input validation of the llm_simulation() arguments (includes ellmer_params);
  # the design fields were checked by create_design()
  ._validate_simulation_inputs(factors, design$metadata$models, provider,
                               host_url, iterations,
                               response_schema, seeds, ellmer_params,
                               delay)

  # A NULL host_url for a local provider (ollama, lmstudio) is resolved to
  # its standard endpoint here, so the URL actually used is stored with the
  # call arguments. Cloud providers keep NULL (ellmer's built-in endpoint).
  if (is.null(host_url)) {
    if (tolower(provider) == "openai_compatible") {
      stop("host_url is required when provider is 'openai_compatible'.\n",
           "Pass the base URL of your OpenAI-compatible server, e.g.\n",
           "  host_url = 'http://localhost:1234/v1'.", call. = FALSE)
    }
    host_url <- ._default_host_url(provider)
  }

  # Provider, model name and endpoint of every model in the design
  endpoints <- ._model_endpoints(design$metadata$models, provider, host_url)

  # Default to single-integer rating schema if user does not supply one
  if (is.null(response_schema)) {
    response_schema <- ._default_response_schema()
  }

  # Validate value_range against the schema before the first call; the
  # check itself runs in ._run_single_call() on each extracted answer.
  value_range <- ._validate_value_range(value_range, response_schema)
  if (verbose) {
    ._note_unstated_range(value_range, response_schema,
                          c(prompt, unlist(factors, use.names = FALSE),
                            design$metadata$system_prompt))
  }

  # Capture call arguments for checkpoint validation on resume
  call_args <- list(
    prompt          = prompt,
    items           = items,
    factors         = factors,
    models          = design$metadata$models,
    provider        = provider,
    host_url        = host_url,
    system_prompt   = design$metadata$system_prompt,
    iterations          = iterations,
    response_schema = response_schema,
    value_range     = value_range,
    seeds           = seeds,
    max_text_length = max_text_length,
    max_retries     = max_retries,
    backoff_base    = backoff_base,
    backoff_max     = backoff_max,
    ellmer_params   = ellmer_params,
    delay           = delay,
    track_energy    = track_energy,
    strip_items     = strip_items,
    call_order      = call_order
  )
  # Non-secret options passed through ... (e.g. api_args) can change the
  # model's output, so they are stored and included in the hash.
  chat_args <- ._storable_chat_args(dots)
  if (!is.null(chat_args)) call_args$chat_args <- chat_args

  call_args_hash <- ._hash_call_args(call_args)

  # Build full task grid from design base + iterations. The grid must be the
  # one create_design() built from the stored arguments; an edited grid
  # could not be rebuilt when resuming or replicating the run.
  base_grid <- design$design
  expected_grid <- ._build_condition_grid(items, design$metadata$models,
                                          design$metadata$system_prompt, factors)
  if (!isTRUE(all.equal(base_grid, expected_grid, check.attributes = FALSE))) {
    stop("design$design does not match the design's prompt, items, models, ",
         "system prompts and factors. Create a new design with create_design() ",
         "instead of editing the condition grid.", call. = FALSE)
  }
  tasks <- ._extend_grid_with_iterations(base_grid, iterations)
  total_calls <- nrow(tasks)

  if (!is.null(seeds) && length(seeds) != total_calls) {
    stop("seeds must contain one seed per LLM call: expected ", total_calls,
         " (", nrow(base_grid), " design rows x ", iterations,
         " iterations), got ", length(seeds), ".", call. = FALSE)
  }

  # Check for existing checkpoint
  resuming <- FALSE
  if (!is.null(checkpoint_dir)) {
    saved <- ._load_checkpoint(checkpoint_dir, call_args_hash, call_args)
    if (!is.null(saved)) {
      resuming <- TRUE
      # A checkpoint kept with cleanup = FALSE already holds the
      # whole run; the result is then rebuilt from it without new calls.
      if (verbose && nrow(saved$results) >= total_calls) {
        message("All ", total_calls, " calls are already saved in the checkpoint in '",
                checkpoint_dir, "'. No new calls are made; the result is built ",
                "from the checkpoint.")
      } else if (verbose) {
        message("Resuming from checkpoint at call ", saved$seed_idx,
                " (", nrow(saved$results), " completed calls)")
      }
    }
  }

  # Seeds + result buffer
  if (resuming) {
    all_seeds <- saved$seed_array
    if (length(all_seeds) != total_calls) {
      stop("The checkpoint in '", checkpoint_dir, "' holds ", length(all_seeds),
           " seeds for a run of ", total_calls, " calls.", call. = FALSE)
    }
    first_task <- saved$seed_idx  # checkpoint field keeps its historical name
    result_count <- nrow(saved$results)
  } else {
    all_seeds <- ._generate_seeds(total_calls, seeds)
    first_task <- 1
    result_count <- 0
  }

  # Versions recorded in the checkpoint are compared with the installed
  # ones. A resume that adds calls with another llmsim or ellmer version
  # gives a warning, and the result records all versions. Checkpoints
  # without recorded versions are not compared.
  current_versions <- list(
    llmsim = as.character(utils::packageVersion("llmsim")),
    ellmer = as.character(utils::packageVersion("ellmer"))
  )
  run_versions <- current_versions
  if (resuming) {
    # A complete checkpoint gets no new calls; its recorded versions are
    # kept as they are
    adds_calls <- result_count < total_calls
    for (pkg in names(current_versions)) {
      stored_ver <- saved[[paste0(pkg, "_version")]]
      if (is.null(stored_ver)) next
      # Recorded versions are kept on every resume
      run_versions[[pkg]] <- if (adds_calls) {
        unique(c(stored_ver, current_versions[[pkg]]))
      } else {
        stored_ver
      }
      if (adds_calls && !current_versions[[pkg]] %in% stored_ver) {
        warning(
          "The checkpoint was written with ", pkg, " ",
          paste(stored_ver, collapse = ", "), ", installed is ",
          current_versions[[pkg]], ". The resumed result mixes calls made ",
          "with both versions.", call. = FALSE
        )
      }
    }
  }

  # Order in which the calls are run. Results are always returned in grid
  # order; the run order is derived from the seeds, so a resumed run
  # continues in the same order.
  run_order <- ._call_order(tasks, all_seeds, call_order)
  if (resuming) ._check_saved_calls(saved$results, tasks, run_order, checkpoint_dir)

  # Models with calls still to run in this session
  remaining_models <- tasks$model[run_order][seq_len(total_calls) > result_count]

  if (resuming && !is.null(saved[["endpoints"]]) && result_count >= total_calls) {
    # Every call is in the checkpoint, so no call runs now: keep the
    # versions the calls actually ran on
    endpoints <- saved[["endpoints"]]
  } else {
    # Exact model versions where the server reports them (Ollama)
    endpoints <- ._add_model_info(endpoints)
    # A resume on another server version or with other model files gives a
    # warning; the result records the versions of both parts of the run.
    # Only models with calls left are compared: the others ran entirely on
    # the earlier versions.
    if (resuming && !is.null(saved[["endpoints"]])) {
      running <- unique(as.character(remaining_models))
      ._warn_endpoint_changes(._endpoint_table(saved[["endpoints"]]),
                              ._endpoint_table(endpoints[endpoints$model %in% running, , drop = FALSE]),
                              "Resumed run")
      endpoints <- ._merge_endpoint_versions(saved[["endpoints"]], endpoints, running)
    }
  }
  run_versions$endpoints <- endpoints

  # A resumed run keeps the start time of the original run.
  sim_start_time <- if (resuming && !is.null(saved[["call_args"]][["started_at"]])) {
    saved[["call_args"]][["started_at"]]
  } else {
    Sys.time()
  }
  call_args$started_at <- sim_start_time

  # A model that cannot be used (wrong name, model not installed, server not
  # running) stops the run here, before any call is made and before the
  # energy tracker starts. Only models with calls still to run are checked.
  ._check_models_usable(remaining_models, provider = provider,
                        host_url = host_url, ellmer_params = ellmer_params, ...)

  # Optional per-call energy tracking (codecarbon via reticulate). "auto"
  # tracks when at least one model runs locally, "on" always tracks, "off"
  # never does. A missing or failing codecarbon only triggers a warning when
  # tracking was requested explicitly (track_energy = "on"); under "auto"
  # the run continues without tracking.
  tracker <- NULL
  energy_explicit <- track_energy == "on"
  any_local <- any(mapply(._is_local_inference, endpoints$provider,
                          endpoints$base_url))
  do_energy <- track_energy == "on" || (track_energy == "auto" && any_local)
  # Nothing to measure when the checkpoint already holds every call
  if (resuming && result_count >= total_calls) do_energy <- FALSE
  if (do_energy) {
    if (._emissions_available()) {
      tracker <- tryCatch(
        ._start_emissions_tracker(._create_emissions_tracker()),
        error = function(e) NULL
      )
      if (is.null(tracker)) {
        if (energy_explicit) {
          warning("Energy tracking requested, but codecarbon failed to start. Continuing without energy tracking.",
                  call. = FALSE)
        }
      } else {
        on.exit(._stop_emissions_tracker(tracker), add = TRUE)
        if (!any_local && verbose) {
          message("Energy tracking is enabled, but provider '", provider,
                  "' targets remote inference; codecarbon only measures local hardware overhead.")
        }
      }
    } else if (energy_explicit) {
      warning("Energy tracking requested, but the 'reticulate' or 'codecarbon' package is unavailable. Continuing without energy tracking.",
              call. = FALSE)
    }
  }

  # Run simulation loop (wrapped for error-time checkpoint save)
  result_df <- ._run_simulation_loop(
    tasks = tasks[run_order, , drop = FALSE],
    seed_order = run_order,
    per_model_progress = call_order != "random",
    items = items,
    prompt = prompt,
    provider = provider,
    host_url = host_url,
    response_schema = response_schema,
    value_range = value_range,
    all_seeds = all_seeds,
    first_task = first_task,
    result_count = result_count,
    resume_results = if (resuming) saved$results else NULL,
    resume_energy_blocks = if (resuming) saved[["energy_blocks"]] else NULL,
    checkpoint_dir = checkpoint_dir,
    checkpoint_interval = checkpoint_interval,
    call_args_hash = call_args_hash,
    call_args = call_args,
    versions = run_versions,
    max_retries = max_retries,
    backoff_base = backoff_base,
    backoff_max = backoff_max,
    ellmer_params = ellmer_params,
    delay = delay,
    verbose = verbose,
    show_errors = show_errors,
    tracker = tracker,
    ...
  )

  energy_blocks <- attr(result_df, "energy_blocks")
  attr(result_df, "energy_blocks") <- NULL

  # Defensive probe: if energy tracking was active and at least one call
  # actually ran, but no block energy was recorded, warn. This surfaces a
  # codecarbon version whose task API (start_task/stop_task) does not
  # expose energy, which would otherwise silently yield all-NA energy values.
  if (!is.null(tracker) && nrow(result_df) > 0L &&
      any(is.finite(result_df[["duration_ms"]])) &&
      all(is.na(result_df[["energy_kwh_share"]]))) {
    warning(
      "Energy tracking was active, but no energy was recorded ",
      "(all energy_kwh_share values are NA). Your installed codecarbon version may ",
      "not expose task energy via stop_task(). Check the codecarbon API, ",
      "or set track_energy = 'off' to disable tracking.",
      call. = FALSE
    )
  }

  if (nrow(result_df) == total_calls) {
    result_df <- result_df[order(run_order), , drop = FALSE]
  }

  ._warn_failed_calls(result_df)

  unseeded <- unique(result_df$model[is.na(result_df$seed)])
  if (length(unseeded) > 0) {
    warning("The provider of model(s) ", paste(unseeded, collapse = ", "),
            " does not support seeds, so these calls were not seeded ",
            "(their seed column is NA). Their outputs cannot be reproduced ",
            "by seed.", call. = FALSE)
  }

  if (nrow(result_df) != total_calls) {
    stop("The simulation produced ", nrow(result_df), " result rows for ",
         total_calls, " calls.",
         if (!is.null(checkpoint_dir))
           paste0(" The checkpoint in '", checkpoint_dir, "' has been kept."),
         call. = FALSE)
  }

  # Slim long factor levels and system prompts to short IDs, then turn the
  # design columns into factors in the order of the design
  slim_out <- ._slim_factor_levels(result_df, factors, factor_labels, max_text_length,
                                   system_prompt = design$metadata$system_prompt)
  slim_out$result_df <- ._as_design_factors(
    slim_out$result_df,
    models          = design$metadata$models,
    system_prompt   = design$metadata$system_prompt,
    factors         = factors,
    factor_mappings = slim_out$factor_mappings
  )

  sim_end_time <- Sys.time()

  rownames(slim_out$result_df) <- seq_len(total_calls)
  result <- ._build_simulation_result(
    data            = slim_out$result_df,
    call_args       = call_args,
    call_args_hash = call_args_hash,
    full_call       = ._redact_dots_in_call(match.call(), known_params),
    condition_grid  = tasks,
    seeds           = all_seeds,
    factor_mappings = slim_out$factor_mappings,
    start_time      = sim_start_time,
    end_time        = sim_end_time,
    endpoints       = endpoints,
    run_order       = run_order,
    energy_blocks   = energy_blocks
  )

  # After a resume across versions, all versions that made calls are
  # recorded (checkpoint's first, installed last)
  if (resuming && !identical(run_versions[c("llmsim", "ellmer")], current_versions)) {
    result$metadata$package_version <- run_versions$llmsim
    result$metadata$ellmer_version  <- run_versions$ellmer
  }

  # Optionally redact the item-text vector from the result's metadata. This
  # runs after the call_args_hash above (computed over the full with-items
  # arguments), so the stored hash is the true run identity.
  if (strip_items) {
    result <- ._strip_result(result)
  }

  # The checkpoint is only removed once the complete result exists in memory.
  if (cleanup_on_success && !is.null(checkpoint_dir)) {
    ._remove_checkpoint(checkpoint_dir)
  }

  result
}

#' Select the `...` arguments that may be stored with a result
#'
#' Top-level arguments whose name suggests a credential (API key, token,
#' password, authentication header, ...) are left out; for ellmer these
#' are `api_key`, `api_headers`, `credentials` and the like. Inside nested
#' options such as `api_args` (the request body), only fields whose whole
#' name is a credential name are left out: names like
#' `max_completion_tokens` or `budget_tokens` are settings, and dropping
#' them would make a continued run use other settings than the original.
#'
#' @param dots The `list(...)` passed to [llm_simulation()].
#'
#' @return A named list, or `NULL` if nothing is kept.
#'
#' @noRd
._storable_chat_args <- function(dots) {
  nm <- names(dots)
  if (length(dots) == 0 || is.null(nm)) return(NULL)
  secret <- grepl("key|token|secret|password|credential|header|auth", nm,
                  ignore.case = TRUE)
  keep <- dots[nzchar(nm) & !secret]
  if (length(keep) == 0) return(NULL)
  # Options such as api_args can hold credentials in nested elements;
  # there only exact credential names are dropped
  secret_names <- c("api_key", "apikey", "key", "x-api-key", "token", "access_token",
                    "auth_token", "bearer", "secret", "client_secret", "password",
                    "authorization", "credentials", "headers", "api_headers")
  drop_secrets <- function(x) {
    if (!is.list(x) || is.null(names(x))) return(x)
    x <- x[!tolower(names(x)) %in% secret_names]
    lapply(x, drop_secrets)
  }
  keep <- lapply(keep, drop_secrets)
  # Sorted by name, so the order in which options are given does not
  # change the checkpoint hash
  keep[order(names(keep))]
}

#' Combine stored and newly supplied `...` arguments
#'
#' @param stored Named list of stored arguments (`call_args$chat_args`), or
#'   `NULL`.
#' @param supplied Named list of arguments supplied now; these take
#'   precedence over stored values of the same name.
#'
#' @return A list.
#'
#' @noRd
._merge_chat_args <- function(stored, supplied) {
  if (is.null(stored)) return(supplied)
  c(stored[setdiff(names(stored), names(supplied))], supplied)
}

#' Rebuild the sim_design from stored call arguments
#'
#' The design of a run reconstructed from the `call_args` a result or
#' checkpoint stores; used by `continue_simulation()`,
#' `extend_simulation()` and `replicate_simulation()`.
#'
#' @param call_args Named list of stored call arguments.
#' @param items Optional item vector overriding the stored one (for results
#'   whose items were redacted).
#'
#' @return A `sim_design` object.
#'
#' @noRd
._design_from_call_args <- function(call_args, items = NULL) {
  create_design(
    prompt        = call_args$prompt,
    items         = if (is.null(items)) call_args$items else items,
    models        = call_args$models,
    system_prompt = call_args$system_prompt,
    factors       = call_args$factors
  )
}

#' The shared llm_simulation() arguments for re-running stored call arguments
#'
#' The arguments every re-run takes unchanged from the stored ones
#' (provider, server address, schema, value range, text shortening, retry,
#' model settings, delay, energy tracking, call order), with the defaults
#' for results of older package versions in one place, plus the given
#' `design`. Each caller adds its own remaining arguments (iterations,
#' seeds, checkpoint, item removal, messages) and overrides these where it
#' changes them.
#'
#' @param call_args Named list of stored call arguments.
#' @param design The `sim_design` for the new run
#'   (see `._design_from_call_args()`).
#'
#' @return A named list of arguments for `llm_simulation()`.
#'
#' @noRd
._rerun_args <- function(call_args, design) {
  list(
    design          = design,
    provider        = call_args$provider,
    host_url        = call_args$host_url,
    response_schema = call_args$response_schema,
    value_range     = call_args$value_range,
    max_text_length = call_args$max_text_length,
    retry           = retry_options(max_retries  = call_args$max_retries,
                                    backoff_base = call_args$backoff_base,
                                    backoff_max  = call_args$backoff_max),
    ellmer_params   = call_args$ellmer_params,
    delay           = call_args$delay,
    track_energy    = if (is.null(call_args$track_energy)) "auto" else call_args$track_energy,
    call_order      = if (is.null(call_args$call_order)) "grid" else call_args$call_order
  )
}

#' One-line version of a failure reason, for the warning after a run
#'
#' Keeps the first line of the message. For HTTP errors that line is only
#' the status (e.g. `"HTTP 429 Too Many Requests."`), and 'ellmer' gives the
#' provider's explanation on the next line, after a bullet symbol; its first
#' sentence is added, so the warning tells a rate limit from an empty
#' account. The result is cut to 160 characters.
#'
#' @param reason Character scalar, a `failure_reason`.
#'
#' @return Character scalar.
#'
#' @noRd
._short_failure_reason <- function(reason) {
  lines <- strsplit(reason, "\n", fixed = FALSE)[[1]]
  # An error without a message would otherwise give NA here
  if (length(lines) == 0 || !nzchar(trimws(lines[1]))) return("(no error message)")
  short <- lines[1]
  if (grepl("^HTTP [0-9]{3}", short) && length(lines) > 1) {
    # Drop the bullet symbol ('cli' bullets, or their ASCII forms), keep
    # the first sentence
    detail <- trimws(sub("^\\s*([\u2139\u2716\u2714\u2022\u2192!*>]|[ixv](?=\\s))\\s*", "",
                         lines[2], perl = TRUE))
    detail <- sub("^(.*?[.!?])\\s.*$", "\\1", detail, perl = TRUE)
    if (nzchar(detail)) short <- paste(short, detail)
  }
  if (nchar(short) > 160) short <- paste0(substr(short, 1, 157), "...")
  short
}

#' Warn when LLM calls failed
#'
#' Failed calls are kept in the result (with `NA` responses), so a run can
#' finish "successfully" with many failures. This warning reports how many
#' calls failed and the most common reasons.
#'
#' @param result_df Result data frame with a `failure_reason` column.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._warn_failed_calls <- function(result_df) {
  reasons <- result_df$failure_reason[!is.na(result_df$failure_reason)]
  if (length(reasons) == 0) return(invisible(NULL))
  # One short line per message, so similar errors group together
  short <- vapply(reasons, ._short_failure_reason, character(1), USE.NAMES = FALSE)
  top <- sort(table(short), decreasing = TRUE)[seq_len(min(3, length(unique(short))))]
  warning(length(reasons), " of ", nrow(result_df), " LLM calls failed or ",
          "returned invalid values. Most common reasons:\n",
          paste0("  - ", names(top), " (", as.integer(top), "x)", collapse = "\n"),
          "\nSee the failure_reason column for details.", call. = FALSE)
}

#' The call arguments that determine which LLM calls are made
#'
#' Settings that only affect pacing or what is stored afterwards (`delay`,
#' `max_text_length`, `track_energy`, `strip_items`) and the run's start
#' time are left out, so they can differ when resuming. Values that
#' describe the same run are written the same way: the default call order
#' and `value_range = NULL` as missing entries, value ranges sorted by
#' name, the response schema as its plain-list description, and whole
#' numbers as integers or doubles regardless of how they were typed (e.g.
#' `iterations = 10` and `10L`, `temperature = 1` and `1L`).
#'
#' @param call_args Named list of call arguments, as built by
#'   `llm_simulation()`.
#'
#' @return The normalized named list.
#'
#' @noRd
._hashable_call_args <- function(call_args) {
  hashed <- call_args
  hashed[c("delay", "max_text_length", "track_energy", "strip_items",
           "started_at")] <- NULL
  # The default order is hashed like a missing value, so checkpoints
  # without a call_order entry still match.
  if (identical(hashed$call_order, "grid")) hashed$call_order <- NULL
  # value_range = NULL is hashed like a missing entry, so checkpoints
  # written before value ranges existed (or without one) stay valid.
  if (is.null(hashed$value_range)) hashed$value_range <- NULL
  # The order of the entries does not change the check
  if (!is.null(hashed$value_range)) {
    hashed$value_range <- hashed$value_range[order(names(hashed$value_range))]
  }
  hashed$response_schema <- ._describe_response_schema(hashed$response_schema)
  # 10 and 10L describe the same run
  for (nm in c("iterations", "max_retries")) {
    if (is.numeric(hashed[[nm]])) hashed[[nm]] <- as.integer(hashed[[nm]])
  }
  for (nm in c("seeds", "backoff_base", "backoff_max")) {
    if (is.numeric(hashed[[nm]])) hashed[[nm]] <- as.numeric(hashed[[nm]])
  }
  # temperature = 1L and 1 describe the same run; doubles are left as they
  # are, so the hash of runs with doubles is unchanged
  if (!is.null(hashed$ellmer_params)) {
    hashed$ellmer_params <- ._integers_as_doubles(hashed$ellmer_params)
  }
  hashed
}

#' Integers in a (nested) list as doubles
#'
#' @param x A list or value.
#'
#' @return `x` with every integer vector turned into a double vector.
#'
#' @noRd
._integers_as_doubles <- function(x) {
  if (is.list(x)) {
    out <- lapply(x, ._integers_as_doubles)
    attributes(out) <- attributes(x)
    return(out)
  }
  if (is.integer(x) && !is.factor(x)) {
    out <- as.numeric(x)
    names(out) <- names(x)
    return(out)
  }
  x
}

#' Hash the call arguments that determine which LLM calls are made
#'
#' The hash is stored in each checkpoint, and a run only resumes from a
#' checkpoint whose hash matches (see `._hashable_call_args()` for what is
#' included).
#'
#' @param call_args Named list of call arguments, as built by
#'   `llm_simulation()`.
#'
#' @return Character scalar hash.
#'
#' @noRd
._hash_call_args <- function(call_args) {
  digest::digest(._hashable_call_args(call_args))
}

#' Endpoint table of a resumed run with the versions of both parts
#'
#' Where the server version or the model digest of a model changed between
#' the saved and the resumed part of a run, the field holds every value the
#' model's calls ran on, e.g. `"0.12.9, 0.40.16"`; a value is added only
#' once, however often the run is resumed. Models without calls in the
#' resumed part keep their saved values.
#'
#' @param saved,current Endpoint tables of the saved and the resumed part.
#' @param models Models with calls in the resumed part.
#'
#' @return `current` with merged `server_version` and `model_digest`.
#'
#' @noRd
._merge_endpoint_versions <- function(saved, current, models = current$model) {
  if (!is.data.frame(saved)) return(current)
  for (field in intersect(c("server_version", "model_digest"), names(current))) {
    if (!field %in% names(saved)) next
    before <- saved[[field]][match(current$model, saved$model)]
    now <- current[[field]]
    merged <- before
    for (i in which(current$model %in% models)) {
      if (is.na(now[i])) next
      parts <- if (is.na(before[i])) character(0) else strsplit(before[i], ", ", fixed = TRUE)[[1]]
      merged[i] <- if (now[i] %in% parts) before[i] else paste(c(parts, now[i]), collapse = ", ")
    }
    current[[field]] <- merged
  }
  current
}
