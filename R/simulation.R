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
#'   **Tip.** The check does not tell the model anything: state the range
#'   in the prompt or in the schema description as well (e.g.
#'   `type_integer("Rating from 1 to 9")`). A message points out bounds
#'   that appear neither in the prompt (template, factor levels, system
#'   prompts) nor in the field description (shown with `verbose = TRUE`).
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
#'   **Why shuffle?** Things can change slowly during a run, e.g. server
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
#' first call. If the first call of a model is rejected with HTTP status 401
#' (wrong or missing key), 403 (no access) or 404 (unknown model or
#' address), the run stops there. Calls made before are saved when a
#' checkpoint folder is set; after fixing a key, continue with
#' [continue_simulation()]. Other failures, and any failure after a model's
#' first call, do not stop the run; they are recorded in `failure_reason`.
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
  checkmate::assertLogical(verbose, len = 1, .var.name = "verbose")
  checkmate::assertLogical(show_errors, len = 1, .var.name = "show_errors")
  checkmate::assertChoice(track_energy, c("auto", "on", "off"),
                          .var.name = "track_energy")
  checkmate::assertLogical(strip_items, len = 1,
                           .var.name = "strip_items")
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

  # Input validation (includes ellmer_params)
  ._validate_simulation_inputs(prompt, items, factors,
                               design$metadata$models, provider,
                               host_url, design$metadata$system_prompt,
                               iterations,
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
    warning("No response schema specified -- defaulting to a single integer rating")
    response_schema <- ellmer::type_object(
      rating = ellmer::type_integer("Rating")
    )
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
    seed_idx <- saved$seed_idx
    result_count <- nrow(saved$results)
  } else {
    all_seeds <- ._generate_seeds(total_calls, seeds)
    seed_idx <- 1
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

  checkpoint_counter <- 0

  # Exact model versions where the server reports them (Ollama)
  endpoints <- ._add_model_info(endpoints)
  # A resume on another server version or with other model files gives a
  # warning; the result records the versions of both parts of the run
  if (resuming && !is.null(saved[["endpoints"]]) && result_count < total_calls) {
    ._warn_endpoint_changes(._endpoint_table(saved[["endpoints"]]),
                            ._endpoint_table(endpoints), "Resumed run")
    endpoints <- ._merge_endpoint_versions(saved[["endpoints"]], endpoints)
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
  remaining_models <- tasks$model[run_order][seq_len(total_calls) > result_count]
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
    seed_idx = seed_idx,
    result_count = result_count,
    resume_results = if (resuming) saved$results else NULL,
    resume_energy_blocks = if (resuming) saved[["energy_blocks"]] else NULL,
    checkpoint_counter = checkpoint_counter,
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
  # First line of each message, shortened, so similar errors group together
  short <- substr(sub("\n.*$", "", reasons), 1, 120)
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

#' Apply inter-call delay
#'
#' Internal wrapper around [Sys.sleep()] that allows mocking in tests.
#'
#' @param seconds Numeric >= 0. Seconds to sleep.
#'
#' @noRd
._apply_delay <- function(seconds) {
  if (seconds > 0) Sys.sleep(seconds)
}

# ------------------------------------------------------------------
# Inner simulation loop -- wrapped for error-time checkpoint save
# ------------------------------------------------------------------

#' Draw the progress line
#'
#' Redraws the whole line (bar, percentage and remaining time) from its
#' start, so the remaining-time text replaces the previous one instead of
#' being appended to it.
#'
#' @param done Number of completed calls.
#' @param total Number of calls in the progress group.
#' @param remaining Estimated seconds left, or `NA`.
#' @param width Width of the bar in characters.
#'
#' @noRd
._draw_progress <- function(done, total, remaining = NA_real_, width = 50) {
  share <- if (total > 0) min(done / total, 1) else 1
  filled <- round(width * share)
  eta <- if (is.na(remaining) || done >= total) "" else
    paste0("~", ._format_duration(remaining), " left")
  # The fixed-width ETA field overwrites a longer previous text
  cat(sprintf("\r  |%s%s| %3d%% %-14s", strrep("=", filled), strrep(" ", width - filled),
              round(100 * share), eta))
  utils::flush.console()
  invisible(NULL)
}

#' Format a number of seconds as a short duration
#'
#' @param seconds Numeric scalar.
#'
#' Below a minute the time is rounded to 5 seconds, so that the remaining
#' time does not jump by a second or two after each call; a time that
#' rounds to 60 seconds is shown as `"1m"`.
#'
#' @return Character scalar such as `"<10s"`, `"45s"`, `"12m"` or `"3.5h"`.
#'
#' @noRd
._format_duration <- function(seconds) {
  if (seconds < 10) {
    "<10s"
  } else if (seconds < 57.5) {
    sprintf("%.0fs", 5 * round(seconds / 5))
  } else if (seconds < 5400) {
    sprintf("%.0fm", max(1, seconds / 60))
  } else {
    sprintf("%.1fh", seconds / 3600)
  }
}

#' Check that a checkpoint holds the first calls of the run order
#'
#' A resumed run continues after the calls saved in the checkpoint, so these
#' must be exactly the first calls of the (recomputed) run order. Otherwise
#' some calls would run twice and others never.
#'
#' @param saved_results Rows saved in the checkpoint.
#' @param tasks Condition grid with one row per call, in grid order.
#' @param run_order Permutation of `tasks` in which the calls run.
#' @param checkpoint_dir Checkpoint folder, for the message.
#'
#' @return `invisible(NULL)`; an error if the saved calls do not match.
#'
#' @noRd
._check_saved_calls <- function(saved_results, tasks, run_order, checkpoint_dir) {
  n <- nrow(saved_results)
  if (n == 0 || !all(c("condition_id", "iteration") %in% names(saved_results))) {
    return(invisible(NULL))
  }
  expected <- tasks[run_order[seq_len(n)], c("condition_id", "iteration")]
  saved <- saved_results[, c("condition_id", "iteration")]
  same <- as.integer(saved$condition_id) == as.integer(expected$condition_id) &
    as.integer(saved$iteration) == as.integer(expected$iteration)
  if (!isTRUE(all(same))) {
    stop("The calls saved in the checkpoint in '", checkpoint_dir, "' are not the ",
         "first ", n, " calls of this run's call order (first difference at call ",
         which(!same)[1], "). Continuing would repeat some calls and skip others. ",
         "Start a fresh run in a new checkpoint folder.", call. = FALSE)
  }
  invisible(NULL)
}

#' Endpoint table of a resumed run with the versions of both parts
#'
#' Where the server version or the model digest of a model changed between
#' the saved and the resumed part of a run, the field holds both values,
#' e.g. `"0.12.9, 0.40.16"`.
#'
#' @param saved,current Endpoint tables of the saved and the resumed part.
#'
#' @return `current` with merged `server_version` and `model_digest`.
#'
#' @noRd
._merge_endpoint_versions <- function(saved, current) {
  if (!is.data.frame(saved)) return(current)
  for (field in intersect(c("server_version", "model_digest"), names(current))) {
    if (!field %in% names(saved)) next
    before <- saved[[field]][match(current$model, saved$model)]
    both <- !is.na(before) & !is.na(current[[field]]) & before != current[[field]]
    current[[field]][both] <- paste(before[both], current[[field]][both], sep = ", ")
    keep <- is.na(current[[field]]) & !is.na(before)
    current[[field]][keep] <- before[keep]
  }
  current
}

#' Determine the order in which the calls of a simulation are run
#'
#' `"grid"` runs the calls in condition-grid order (models one after
#' another; within a model, all iterations of a condition back to back).
#' `"random_within_model"` keeps models one after another but shuffles the
#' calls within each model. `"random"` shuffles all calls. Shuffling spreads
#' slow changes over time (server load, rate limiting, model updates) evenly
#' across conditions instead of confounding them with condition order.
#'
#' The shuffle uses a random number stream derived from the seeds, so the
#' same seeds always give the same order, and the user's random number
#' state is left unchanged.
#'
#' @param tasks Condition grid with one row per call.
#' @param seeds Seeds in grid order.
#' @param call_order One of `"grid"`, `"random_within_model"`, `"random"`.
#'
#' @return Integer vector: grid positions in run order.
#'
#' @noRd
._call_order <- function(tasks, seeds, call_order = "grid") {
  n <- nrow(tasks)
  if (call_order == "grid" || n < 2) return(seq_len(n))

  ._with_local_seed(sum(as.numeric(seeds)) %% .Machine$integer.max, {
    if (call_order == "random") {
      sample.int(n)
    } else {
      # Model blocks keep the grid's model order; calls within each block
      # are shuffled.
      model_seq <- unique(tasks$model)
      unlist(lapply(model_seq, function(m) {
        idx <- which(tasks$model == m)
        idx[sample.int(length(idx))]
      }), use.names = FALSE)
    }
  })
}

#' Evaluate an expression with a temporary random seed
#'
#' Sets the seed, evaluates `expr`, and restores the previous random number
#' state afterwards.
#'
#' @param seed Integer seed.
#' @param expr Expression to evaluate.
#'
#' @return The value of `expr`.
#'
#' @noRd
._with_local_seed <- function(seed, expr) {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = globalenv())
  old_kind <- RNGkind()
  on.exit({
    suppressWarnings(RNGkind(old_kind[1], old_kind[2], old_kind[3]))
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  })
  # R's default generator, whatever the session uses, so that the same seed
  # gives the same draws in every session (e.g. the call order of a resumed
  # run after RNGkind("L'Ecuyer-CMRG") was set for parallel work)
  suppressWarnings(set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
                            sample.kind = "Rejection"))
  expr
}

#' Run all LLM calls of a simulation
#'
#' Runs the calls in the order of the rows of `tasks`, skipping those
#' already completed in a checkpoint (`seed_idx`), and returns one result
#' row per call in that order. Checkpoints are written every
#' `checkpoint_interval` calls, on error or interrupt, and at the end.
#'
#' @param tasks Condition grid in run order.
#' @param seed_order Integer vector: for each row of `tasks`, its position
#'   in `all_seeds` (the grid position of the call).
#' @param per_model_progress Logical: show one progress bar per model (calls
#'   of a model run consecutively) instead of one bar for all calls.
#' @param all_seeds Seeds in grid order; stored unchanged in checkpoints.
#' @param seed_idx Position in `tasks` of the first call still to run.
#' @param result_count Number of calls already completed.
#' @param resume_results Data frame of completed calls from a checkpoint.
#' @param versions Named list of llmsim/ellmer versions to record in
#'   checkpoints (see `._save_checkpoint()`).
#' @inheritParams llm_simulation
#'
#' @return A data frame with one row per call, in run order.
#'
#' @noRd
._run_simulation_loop <- function(tasks, items, prompt, provider, host_url,
                                  response_schema, all_seeds, seed_idx,
                                  value_range = NULL,
                                  result_count,
                                  resume_results = NULL,
                                  checkpoint_counter,
                                  checkpoint_dir, checkpoint_interval,
                                  call_args_hash,
                                  call_args,
                                  versions = NULL,
                                  max_retries, backoff_base, backoff_max,
                                  ellmer_params,
                                  delay,
                                  verbose,
                                  show_errors,
                                  tracker = NULL,
                                  seed_order = seq_len(nrow(tasks)),
                                  per_model_progress = TRUE,
                                  resume_energy_blocks = NULL,
                                  ...) {

  total_calls <- nrow(tasks)

  # Pre-allocated result list -- bind_rows only at checkpoint time & end
  all_results <- vector("list", total_calls)

  # When resuming, pre-fill completed results from the checkpoint so that
  # periodic saves and the final bind_rows include previously finished calls.
  if (!is.null(resume_results) && result_count > 0L) {
    all_results[seq_len(result_count)] <- split(
      resume_results, seq_len(result_count)
    )
  }

  # Completed results bound into one data frame so far. Periodic checkpoints
  # only bind the rows added since the previous save.
  bound_df <- NULL
  bound_n <- 0L
  completed_results <- function() {
    if (result_count > bound_n) {
      bound_df <<- dplyr::bind_rows(bound_df,
                                    all_results[(bound_n + 1):result_count])
      bound_n <<- result_count
    }
    if (is.null(bound_df)) data.frame() else bound_df
  }

  # Energy is measured per block of consecutive calls (one codecarbon task
  # per block). A block ends at each checkpoint save, when the next call
  # belongs to another model (if each model's calls run as one block), and
  # when the run ends or stops. Its energy is then split among its calls by
  # duration (energy_kwh_share), and the measured block is recorded in
  # energy_blocks. Blocks always end before rows are saved or bound, so
  # saved rows carry their final share.
  energy_blocks <- resume_energy_blocks
  # Models whose first call in this session has been made
  models_called <- character()
  block_task <- NULL
  block_first <- NA_integer_
  block_start_time <- NULL
  block_id <- if (is.null(energy_blocks)) 0L else max(c(0L, energy_blocks$block))

  close_block <- function() {
    if (is.null(block_task)) return(invisible(NULL))
    kwh <- ._stop_energy_block(tracker, block_task)
    block_task <<- NULL
    if (result_count < block_first) return(invisible(NULL))
    idx <- block_first:result_count
    durations <- vapply(all_results[idx],
                        function(r) suppressWarnings(as.numeric(r$duration_ms)),
                        numeric(1))
    shares <- ._split_block_energy(kwh, durations)
    for (k in seq_along(idx)) {
      all_results[[idx[k]]]$energy_kwh_share <<- shares[k]
    }
    models <- unique(vapply(all_results[idx], function(r) as.character(r$model),
                            character(1)))
    energy_blocks <<- rbind(energy_blocks, data.frame(
      block      = block_id,
      model      = if (length(models) == 1) models else "mixed",
      first_call = block_first,
      last_call  = result_count,
      n_calls    = length(idx),
      seconds    = as.numeric(difftime(Sys.time(), block_start_time, units = "secs")),
      energy_kwh = kwh,
      stringsAsFactors = FALSE
    ))
    invisible(NULL)
  }

  # Progress is shown per model when each model's calls run as one block,
  # otherwise as a single bar over all calls.
  progress_group <- if (per_model_progress) tasks$model else rep("all calls", total_calls)
  group_names <- unique(progress_group)
  group_sizes <- table(progress_group)[group_names]
  current_group <- NULL
  group_done <- 0
  group_done_at_start <- 0
  group_start_time <- Sys.time()
  # pb is the size of the progress group while a bar is shown, else NULL
  pb <- NULL

  close_progress <- function() {
    if (!is.null(pb)) {
      cat("\n")
      pb <<- NULL
    }
  }

  # On an error or a user interrupt (Ctrl-C / Esc), save every completed
  # call before the condition propagates. The checkpoint position is derived
  # from the number of stored results (not the loop index), so a call whose
  # result was already stored is not run a second time on resume.
  save_on_abort <- function(cond) {
    close_progress()
    tryCatch(close_block(), error = function(e) NULL)
    if (is.null(checkpoint_dir)) return(invisible(NULL))
    saved <- tryCatch({
      ._save_checkpoint(completed_results(), all_seeds, result_count + 1,
                        call_args_hash, checkpoint_dir, call_args,
                        energy_blocks = energy_blocks, versions = versions)
      TRUE
    }, error = function(e) {
      warning("Could not save checkpoint: ", conditionMessage(e), call. = FALSE)
      FALSE
    })
    if (saved) {
      message("\n", result_count, " of ", total_calls,
              " calls saved to checkpoint '", checkpoint_dir, "'. ",
              "To resume, run the same call again with this checkpoint folder: ",
              "llm_simulation(), extend_simulation() or replicate_simulation() ",
              "continue where they stopped. A run of llm_simulation() can also ",
              "be resumed with continue_simulation(\"", checkpoint_dir, "\").")
    }
  }

  withCallingHandlers(
    {
      for (t in seq_len(total_calls)) {
        if (t < seed_idx) next

        # Start a new progress bar when the progress group changes
        if (verbose && !identical(progress_group[t], current_group)) {
          close_progress()
          current_group <- progress_group[t]
          g_idx <- match(current_group, group_names)
          # Calls of this group already completed (when resuming)
          group_done <- sum(progress_group[seq_len(t - 1)] == current_group)
          group_done_at_start <- group_done
          group_start_time <- Sys.time()
          if (per_model_progress) {
            cat(sprintf("\nModel %d/%d: %s\n", g_idx, length(group_names),
                        current_group))
          } else {
            # call_order = "random": one bar for all calls of all models
            n_models <- length(unique(tasks$model))
            cat(sprintf("\nAll %d calls (%d model%s, random order)\n", total_calls,
                        n_models, if (n_models == 1) "" else "s"))
          }
          pb <- group_sizes[[g_idx]]
          ._draw_progress(group_done, pb)
        }

        if (!is.null(tracker) && is.null(block_task)) {
          block_id <- block_id + 1L
          block_task <- ._start_energy_block(tracker, block_id)
          block_first <- result_count + 1L
          block_start_time <- Sys.time()
        }

        task <- tasks[t, ]
        item <- items[task$item_id]

        filled_prompt <- ._fill_placeholders(prompt, task, item)

        row_df <- ._run_single_call(
          condition = task,
          item_id   = task$item_id,
          filled_prompt = filled_prompt,
          response_schema = response_schema,
          value_range = value_range,
          seed = all_seeds[seed_order[t]],
          provider = provider,
          host_url = host_url,
          max_retries = max_retries,
          backoff_base = backoff_base,
          backoff_max = backoff_max,
          ellmer_params = ellmer_params,
          show_errors = show_errors,
          retry_setup = t > seed_idx,
          ...
        )

        # A first call of a model that is rejected with 401 (wrong or
        # missing key), 403 (no access) or 404 (unknown model or address)
        # means that every other call of the model would fail the same way,
        # so the run stops here. Later failures of the model are kept as
        # rows and the run continues.
        status <- attr(row_df, "http_status")
        attr(row_df, "http_status") <- NULL
        model_name <- as.character(task$model)
        if (!model_name %in% models_called) {
          models_called <- c(models_called, model_name)
          if (isTRUE(status %in% c(401, 403, 404))) {
            stop("Model \"", model_name, "\" cannot be used (HTTP ", status,
                 "), so the run was stopped at its first call:\n",
                 row_df$failure_reason[1], call. = FALSE)
          }
        }

        # The row is stored before the count is increased, so an interrupt
        # between the two lines never leaves a count without its row
        all_results[[result_count + 1]] <- row_df
        result_count <- result_count + 1

        # Inter-call delay (0 by default, i.e. no-op)
        ._apply_delay(delay)

        if (verbose) {
          group_done <- group_done + 1
          # Remaining time, estimated from the calls run in this session
          run_now <- group_done - group_done_at_start
          remaining <- if (run_now > 1) {
            elapsed <- as.numeric(difftime(Sys.time(), group_start_time, units = "secs"))
            elapsed / run_now * (pb - group_done)
          } else {
            NA_real_
          }
          ._draw_progress(group_done, pb, remaining)
        }

        # Periodic checkpoint save; the energy block ends before it
        checkpoint_counter <- checkpoint_counter + 1
        save_now <- checkpoint_counter >= checkpoint_interval
        model_changes <- per_model_progress && t < total_calls &&
          tasks$model[t + 1] != tasks$model[t]
        if (save_now || model_changes || t == total_calls) close_block()
        if (save_now) {
          ._save_checkpoint(completed_results(), all_seeds,
                           result_count + 1, call_args_hash, checkpoint_dir, call_args,
                           energy_blocks = energy_blocks, versions = versions)
          checkpoint_counter <- 0
        }
      }

      close_progress()
    },
    error = save_on_abort,
    interrupt = save_on_abort
  )

  close_block()
  result_df <- completed_results()

  # The final checkpoint always holds the complete result. It is removed by
  # llm_simulation() once the sim_result has been built successfully (when
  # checkpoint_options(cleanup = TRUE)).
  if (!is.null(checkpoint_dir)) {
    ._save_checkpoint(result_df, all_seeds,
                      total_calls + 1, call_args_hash, checkpoint_dir, call_args,
                      energy_blocks = energy_blocks, versions = versions)
  }

  attr(result_df, "energy_blocks") <- energy_blocks
  result_df
}

# ------------------------------------------------------------------
# Single LLM call -- returns a one-row data frame
# ------------------------------------------------------------------

._run_single_call <- function(condition, item_id, filled_prompt,
                              response_schema, value_range = NULL, seed,
                              provider, host_url,
                              max_retries, backoff_base, backoff_max,
                              ellmer_params,
                              show_errors,
                              retry_setup = FALSE,
                              ...) {

  call_start <- Sys.time()

  resolved_params <- ._model_params(ellmer_params, condition$model)

  create_chat <- function() {
    ._create_chat_handle(
      provider = provider,
      model    = condition$model,
      host_url = host_url,
      system_prompt = condition$system_prompt,
      seed = seed,
      ellmer_params = resolved_params,
      ...
    )
  }
  # Creating a chat can contact the server (e.g. Ollama checks that the
  # model is installed). Once calls have succeeded in this session, a
  # failure here is most likely temporary (server restarting), so it is
  # retried; before that it points to a configuration error and stops the
  # run right away.
  chat_handle <- if (retry_setup) {
    ._retry_on_error(create_chat, max_retries, backoff_base, backoff_max)
  } else {
    create_chat()
  }

  llm_result <- ._dispatch_with_retry(chat_handle, filled_prompt, response_schema,
                                      max_retries, backoff_base, backoff_max)

  # Values that do not match their declared schema type are stored as NA
  # and reported in failure_reason.
  schema_fields <- ._extract_schema_fields(llm_result$parsed, response_schema)
  problems <- attr(schema_fields, "problems")
  attr(schema_fields, "problems") <- NULL
  # Values outside a declared value_range are rejected the same way: NA +
  # problem text, while the other fields of the call are kept. The check
  # runs here, while the model's answer is still available, so the
  # failure_response rule below keeps it for these rows without extra code.
  if (!is.null(value_range)) {
    vr_check <- ._check_value_range(schema_fields, value_range)
    schema_fields <- vr_check$fields
    problems <- c(problems, vr_check$problems)
  }
  failure_reason <- llm_result$metadata$failure_reason
  if (length(problems) > 0) {
    failure_reason <- paste(c(if (!is.na(failure_reason)) failure_reason, problems),
                            collapse = "; ")
  }
  # The model's raw answer is kept only for failed or invalid calls, where it
  # shows what the model actually returned (capped to keep results small).
  failure_response <- llm_result$metadata$failure_response
  failure_response <- if (is.na(failure_reason) || is.null(failure_response)) {
    NA_character_
  } else {
    substr(as.character(failure_response), 1, 10000)
  }

  if (show_errors && !is.na(failure_reason)) {
    message(sprintf("[ERROR] model=%s, item_id=%d, iteration=%d: %s",
                    condition$model,
                    condition$item_id,
                    condition$iteration,
                    failure_reason))
  }

  temperature_val <- if (is.list(resolved_params) &&
                         "temperature" %in% names(resolved_params)) {
    resolved_params[["temperature"]]
  } else {
    NA_real_
  }

  base_row <- data.frame(
    temperature          = temperature_val,
    iteration_start_time = call_start,
    duration_ms          = llm_result$metadata$duration_ms,
    tokens_in            = llm_result$metadata$tokens_in,
    tokens_out           = llm_result$metadata$tokens_out,
    cost_usd             = llm_result$metadata$cost_usd,
    failure_reason       = as.character(failure_reason),
    failure_response     = failure_response,
    number_of_retries    = llm_result$metadata$number_of_retries,
    seed                 = if (isFALSE(attr(chat_handle, "seed_applied"))) NA_real_ else seed,
    # Filled in by the simulation loop when the call's energy block ends
    energy_kwh_share     = NA_real_,
    stringsAsFactors = FALSE
  )

  row <- cbind(condition, base_row, schema_fields)
  # The HTTP status of a failed call lets the loop tell configuration errors
  # (wrong key, unknown model) from other failures; it is not a column.
  status <- llm_result$metadata$http_status
  attr(row, "http_status") <- if (is.null(status)) NA_real_ else status
  row
}


#' Generate seeds for LLM calls
#'
#' Creates a numeric vector of unique seeds, one per LLM call.
#'
#' @param n The total number of seeds required.
#' @param seeds Optional pre-generated seeds. If `NULL`, seeds are drawn
#'   uniformly from the integer range `1` to `1e9` without replacement.
#'
#' @return A numeric vector of length `n`.
#'
#' @noRd
._generate_seeds <- function(n, seeds = NULL) {
  if (is.null(seeds)) {
    # sample.int() samples directly from the range without materializing
    # the full 1:1e9 vector (a ~4 GB allocation).
    sample.int(1e9, size = n, replace = FALSE)
  } else {
    checkmate::assertNumeric(seeds, len = n, any.missing = FALSE)
    seeds
  }
}
#' Replace long factor levels with short IDs to slim result rows
#'
#' Uses the pre-generated factor labels from the design metadata as the
#' authoritative source for IDs. If any level of a factor is longer than
#' \code{max_text_length} characters, all levels of that factor are replaced
#' by their labels (the names of the levels, or IDs such as
#' \code{example_1}). System prompts are treated the same way, with the
#' labels from `._system_prompt_labels()`; their mapping is stored under
#' `system_prompt`.
#'
#' @param result_df The results data frame from the simulation loop.
#' @param factors The named list of experimental factors passed to
#'   \code{llm_simulation()}.
#' @param factor_labels Named list of pre-generated factor labels from
#'   \code{sim_design$metadata$factor_labels}.
#' @param max_text_length Integer. A factor is slimmed if any of its levels
#'   is longer than this many characters. Set to \code{NULL} (or \code{0}) to
#'   disable.
#' @param system_prompt Character vector of the design's system prompts, or
#'   `NULL`. Slimmed under the same rule; a mapping entry `system_prompt` is
#'   only added when they are slimmed.
#'
#' @return A list with \code{result_df} (the slimmed data frame) and
#'   \code{factor_mappings} (named list of data frames with `id` and `level` columns
#'   for every factor in the intersection of factors and result_df columns,
#'   plus `system_prompt` when the system prompts were slimmed).
#'
#' @noRd
._slim_factor_levels <- function(result_df, factors, factor_labels, max_text_length = 20,
                                 system_prompt = NULL) {
  if (is.null(max_text_length) || max_text_length <= 0 || nrow(result_df) == 0) {
    return(list(result_df = result_df, factor_mappings = list()))
  }

  mappings <- list()

  for (fac_name in intersect(names(factors), names(result_df))) {
    # Use the original factor-level order (same order as factor_labels) rather
    # than unique(result_df[...]) whose order depends on row appearance.
    levels <- as.character(factors[[fac_name]])
    ids <- factor_labels[[fac_name]]

    # Factors with short levels keep their values (and type, e.g. numeric);
    # their mapping simply lists each level as its own ID.
    needs_slim <- any(nchar(levels, type = "chars") > max_text_length)
    if (needs_slim) {
      result_df[[fac_name]] <- ids[match(result_df[[fac_name]], levels)]
    } else {
      ids <- levels
    }

    mappings[[fac_name]] <- data.frame(id = ids, level = levels,
                                       stringsAsFactors = FALSE)
  }

  # System prompts: same rule; only recorded when slimmed, since unslimmed
  # system prompts keep their full text in the result
  if (!is.null(system_prompt) && "system_prompt" %in% names(result_df) &&
      any(nchar(system_prompt, type = "chars") > max_text_length)) {
    texts <- unname(system_prompt)
    ids <- ._system_prompt_labels(system_prompt)
    result_df$system_prompt <- ids[match(result_df$system_prompt, texts)]
    mappings$system_prompt <- data.frame(id = ids, level = texts,
                                         stringsAsFactors = FALSE)
  }

  list(result_df = result_df, factor_mappings = mappings)
}

#' Turn the design columns of a result into factors in design order
#'
#' `model`, `system_prompt` and every design factor become factors whose
#' levels follow the order given in the design (labels for slimmed
#' columns). A design factor whose levels are all numbers stays numeric.
#' Levels come from the design, so a level without rows (e.g. a model whose
#' calls all failed) is kept.
#'
#' @param result_df The results data frame, after `._slim_factor_levels()`.
#' @param models,system_prompt,factors The design's models, system prompts
#'   and factors.
#' @param factor_mappings The mappings returned by `._slim_factor_levels()`.
#'
#' @return `result_df` with the design columns as factors.
#'
#' @noRd
._as_design_factors <- function(result_df, models, system_prompt, factors,
                                factor_mappings) {
  to_factor <- function(df, col, levels) {
    if (!col %in% names(df)) return(df)
    values <- as.character(df[[col]])
    levels <- unique(c(as.character(levels), setdiff(unique(values), c(levels, NA))))
    df[[col]] <- factor(values, levels = levels)
    df
  }
  result_df <- to_factor(result_df, "model", models)
  sp_levels <- if (!is.null(factor_mappings$system_prompt)) {
    factor_mappings$system_prompt$id
  } else {
    unname(system_prompt)
  }
  result_df <- to_factor(result_df, "system_prompt", sp_levels)
  for (fac in names(factors)) {
    levels <- factors[[fac]]
    mapping <- factor_mappings[[fac]]
    slimmed <- !is.null(mapping) && any(mapping$id != mapping$level)
    if (!slimmed && is.numeric(levels)) next
    result_df <- to_factor(result_df, fac, if (slimmed) mapping$id else unname(levels))
  }
  result_df
}

#' Extract schema fields from an LLM response
#'
#' Builds a one-row data frame with one column per field of the response
#' schema, so that every LLM call contributes exactly one result row and
#' every column keeps the same type across rows:
#' - scalar fields are converted to the type declared in the schema
#'   (`type_integer()` -> integer, `type_number()` -> double,
#'   `type_boolean()` -> logical, `type_string()` / `type_enum()` -> character);
#' - missing fields (failed call, or an optional field the model left out)
#'   become `NA` of the declared type;
#' - array and object fields are stored as a JSON string, e.g. `["a","b"]`.
#'
#' A value that cannot be converted to its declared type (e.g. `"seven"` for
#' an integer field) is stored as `NA`, and a description of the problem is
#' attached as the `"problems"` attribute so the caller can record it in
#' `failure_reason`.
#'
#' @param parsed A list of parsed response fields, or `NULL` on failure.
#' @param response_schema An ellmer `type_object` defining the expected
#'   response structure.
#'
#' @return A one-row data frame with columns matching the schema fields.
#'
#' @noRd
._extract_schema_fields <- function(parsed, response_schema = NULL) {
  if (is.data.frame(parsed)) {
    if (nrow(parsed) > 1) {
      warning("LLM output consists of more than one row in a data frame - only the first row is used")
    }
    parsed <- if (nrow(parsed) == 0) NULL else as.list(parsed[1, , drop = FALSE])
  }

  # Without a schema there is nothing to align to; keep whatever came back.
  if (is.null(response_schema)) {
    if (is.null(parsed)) return(data.frame())
    if (!is.list(parsed)) {
      return(data.frame(response = as.character(parsed), stringsAsFactors = FALSE))
    }
    fields <- lapply(parsed, function(v) ._field_to_scalar(v, NULL)$value)
    return(as.data.frame(fields, stringsAsFactors = FALSE))
  }

  props <- response_schema@properties
  values <- vector("list", length(props))
  names(values) <- names(props)
  problems <- character(0)

  for (field in names(props)) {
    raw <- if (is.list(parsed)) parsed[[field]] else NULL
    converted <- ._field_to_scalar(raw, props[[field]])
    values[[field]] <- converted$value
    if (!is.null(converted$problem)) {
      problems <- c(problems, sprintf("Field '%s': %s", field, converted$problem))
    }
  }

  out <- as.data.frame(values, stringsAsFactors = FALSE, optional = TRUE)
  names(out) <- names(props)
  if (length(problems) > 0) attr(out, "problems") <- problems
  out
}

#' Convert one parsed response field to a length-one value
#'
#' @param value The parsed value for the field (may be `NULL`).
#' @param type The ellmer type declared for the field, or `NULL` if unknown.
#'
#' @return A list with `value` (length-one atomic vector) and `problem`
#'   (`NULL`, or a character description of a failed conversion).
#'
#' @noRd
._field_to_scalar <- function(value, type) {
  target <- ._schema_r_type(type)

  # Arrays and nested objects: keep the full content as JSON text.
  if (target == "json" ||
      (is.null(type) && (is.list(value) || length(value) > 1))) {
    if (is.null(value)) return(list(value = NA_character_, problem = NULL))
    json <- as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null",
                                          na = "null", digits = NA))
    return(list(value = json, problem = NULL))
  }

  na_value <- switch(target,
                     integer = NA_integer_, double = NA_real_,
                     logical = NA, NA_character_)
  if (is.null(value) || length(value) == 0) {
    return(list(value = na_value, problem = NULL))
  }
  # A one-element list (e.g. list(5)) holds a single value
  if (is.list(value) && length(value) == 1 && is.atomic(value[[1]])) {
    value <- value[[1]]
  }
  if (is.list(value) || length(value) > 1) {
    return(list(value = na_value,
                problem = sprintf("expected a single value, got %d values", length(value))))
  }
  if (is.na(value)) {
    return(list(value = na_value, problem = NULL))
  }

  invalid <- function(what) {
    list(value = na_value,
         problem = sprintf("could not convert '%s' to %s", as.character(value), what))
  }
  # TRUE/FALSE are not numbers, and only 0/1 count as booleans
  if (target %in% c("integer", "double") && is.logical(value)) return(invalid(target))
  if (target == "logical" && is.numeric(value) && !value %in% c(0, 1)) {
    return(invalid(target))
  }

  converted <- suppressWarnings(switch(target,
    integer   = {
      num <- as.numeric(value)
      if (!is.na(num) && num == round(num) && abs(num) <= .Machine$integer.max) {
        as.integer(num)
      } else {
        NA_integer_
      }
    },
    double    = as.numeric(value),
    logical   = as.logical(value),
    character = as.character(value),
    value
  ))
  if (is.na(converted)) return(invalid(target))

  if (inherits(type, "ellmer::TypeEnum") && !converted %in% type@values) {
    return(list(value = na_value,
                problem = sprintf("'%s' is not one of the allowed values (%s)",
                                  converted, paste(type@values, collapse = ", "))))
  }
  list(value = converted, problem = NULL)
}

#' Map an ellmer type to the R type used for its result column
#'
#' @param type An ellmer type (S7 object) or `NULL`.
#'
#' @return One of `"integer"`, `"double"`, `"logical"`, `"character"`,
#'   `"json"` (arrays and objects), or `"unknown"`.
#'
#' @noRd
._schema_r_type <- function(type) {
  if (is.null(type)) return("unknown")
  if (inherits(type, "ellmer::TypeBasic")) {
    return(switch(type@type,
                  integer = "integer", number = "double",
                  boolean = "logical", string = "character",
                  "unknown"))
  }
  if (inherits(type, "ellmer::TypeEnum")) return("character")
  if (inherits(type, "ellmer::TypeArray") ||
      inherits(type, "ellmer::TypeObject")) return("json")
  "unknown"
}

#' @importFrom stats complete.cases
NULL

utils::globalVariables(
  c(".data", "across", "all_of", "cur_data", "desc",
    "n", "n_na", "n_out_of_range", "na_rate", "sd",
    "out_of_range",
    "cor", "correlation", "correlation_mean", "single_lower", "single_upper",
    "ci_lower", "ci_upper", "avg_ci_lower", "avg_ci_upper",
    "boot_ci_lower", "boot_ci_upper", "n_items",
    "mae", "rmse", "n_iter", "item_id", "item_text",
    "dimension", "levels", "boot_mean", "criterion", "n_items")
)
