#' Providers that can be named as a prefix in a model string
#'
#' Every `ellmer::chat_<provider>()` function (including `"lmstudio"`).
#'
#' @return Character vector of provider names.
#'
#' @noRd
._known_providers <- function() {
  exports <- getNamespaceExports("ellmer")
  # "lmstudio" (chat_lmstudio(), ellmer >= 0.4.1) is also added explicitly
  unique(c(sub("^chat_", "", grep("^chat_", exports, value = TRUE)), "lmstudio"))
}

#' Providers whose model IDs contain other vendors' names
#'
#' Routers and OpenAI-compatible servers name models like
#' `"openai/gpt-oss-20b"`; for these providers a model string is not split
#' into provider and model (see `._resolve_endpoint()`).
#'
#' @return Character vector of provider names.
#'
#' @noRd
._router_providers <- function() {
  c("openrouter", "lmstudio", "openai_compatible", "vllm", "portkey",
    "huggingface", "cloudflare")
}

#' Default endpoint for a provider when no host_url is given
#'
#' Ollama uses the `OLLAMA_BASE_URL` environment variable if set, otherwise
#' its standard local port; LM Studio likewise uses `LMSTUDIO_BASE_URL`,
#' defaulting to its standard local port. All other providers return `NULL`,
#' so ellmer uses their built-in endpoint.
#'
#' @param provider Character scalar provider name.
#'
#' @return Character scalar URL or `NULL`.
#'
#' @noRd
._default_host_url <- function(provider) {
  switch(tolower(provider),
         ollama   = {
           url <- Sys.getenv("OLLAMA_BASE_URL")
           if (nzchar(url)) url else "http://localhost:11434"
         },
         lmstudio = {
           url <- Sys.getenv("LMSTUDIO_BASE_URL")
           if (nzchar(url)) url else "http://localhost:1234"
         },
         NULL)
}

#' Work out which provider, model name and URL a model string refers to
#'
#' A model string may carry its own provider as a prefix
#' (`"openai/gpt-4.1-nano"`). The prefix only counts as a provider if it
#' names a known ellmer provider; otherwise the whole string is the model
#' name (e.g. LM Studio's `"qwen/qwen3-8b"` with `provider = "lmstudio"`).
#'
#' Routers and OpenAI-compatible servers (see `._router_providers()`) use
#' model IDs such as `"openai/gpt-oss-20b"` or `"deepseek/deepseek-r1"`
#' whose first part is a model vendor, not a provider to switch to. With
#' such a `provider`, the whole model string is the model name; only a
#' prefix naming that provider itself (`"openrouter/openai/gpt-4o-mini"`)
#' is removed. To combine a router with other providers in one design, use
#' a direct provider as `provider` and prefix the router's models with the
#' router name.
#'
#' `host_url` is resolved per model:
#' - a named vector maps model strings to URLs; models not listed use their
#'   provider's default endpoint;
#' - a single unnamed URL applies to models that use `provider` (no prefix,
#'   or a prefix equal to `provider`); models with a different provider
#'   prefix use that provider's default endpoint;
#' - `NULL` uses the provider's default endpoint (see `._default_host_url()`).
#'
#' @param provider Character scalar default provider.
#' @param model Character scalar model string.
#' @param host_url `NULL`, a single URL, or a named character vector.
#'
#' @return A list with `provider` (as given or from the prefix), `model`
#'   (without prefix), `chat_name` (`"<ellmer provider>/<model>"`) and
#'   `base_url` (`NULL` for the provider's built-in endpoint).
#'
#' @noRd
._resolve_endpoint <- function(provider, model, host_url = NULL) {
  model_provider <- provider
  model_name <- model
  has_prefix <- FALSE

  if (grepl("/", model, fixed = TRUE)) {
    prefix <- sub("/.*$", "", model)
    via_router <- tolower(provider) %in% ._router_providers()
    switches <- if (via_router) {
      tolower(prefix) == tolower(provider)
    } else {
      tolower(prefix) %in% ._known_providers()
    }
    if (switches) {
      model_provider <- prefix
      model_name <- sub("^[^/]*/", "", model)
      has_prefix <- TRUE
    }
  }

  if (!is.null(names(host_url))) {
    base_url <- if (model %in% names(host_url)) unname(host_url[[model]]) else NULL
  } else if (!has_prefix || tolower(model_provider) == tolower(provider)) {
    base_url <- host_url
  } else {
    base_url <- NULL
  }
  if (is.null(base_url)) {
    base_url <- ._default_host_url(model_provider)
  }

  ellmer_provider <- tolower(model_provider)
  if (ellmer_provider == "lmstudio") {
    # chat_lmstudio() appends "/v1" to the base URL; a trailing slash and
    # "/v1" are removed here
    base_url <- sub("/+$", "", base_url)
    base_url <- sub("/v1$", "", base_url)
  }

  if (ellmer_provider == "openai_compatible" && is.null(base_url)) {
    stop("host_url is required for model '", model, "' (provider ",
         "'openai_compatible').\n",
         "Pass the base URL of your OpenAI-compatible server, e.g.\n",
         "  host_url = 'http://localhost:1234/v1'.", call. = FALSE)
  }

  list(
    provider  = model_provider,
    model     = model_name,
    chat_name = paste0(ellmer_provider, "/", model_name),
    base_url  = base_url
  )
}

#' Resolve the endpoint of every model in a design
#'
#' @inheritParams ._resolve_endpoint
#' @param models Character vector of model strings.
#'
#' @return A data frame with one row per model and columns `model`,
#'   `provider`, `chat_name` and `base_url` (`NA` for ellmer's built-in
#'   endpoint).
#'
#' @noRd
._model_endpoints <- function(models, provider, host_url = NULL) {
  rows <- lapply(models, function(m) {
    ep <- ._resolve_endpoint(provider, m, host_url)
    data.frame(model = m, provider = ep$provider, chat_name = ep$chat_name,
               base_url = if (is.null(ep$base_url)) NA_character_ else ep$base_url,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Look up version details of Ollama models
#'
#' Queries each Ollama server's `/api/tags` endpoint for the digest (a
#' SHA-256 hash of the model's manifest, which covers the weights, the
#' prompt template and the default parameters), parameter size and
#' quantization of the models in `endpoints`, and `/api/version` for the
#' version of the Ollama server itself. This is a best-effort record: if a
#' server cannot be reached the values are `NA`. The lookup can be
#' switched off with `options(llmsim.record_model_info = FALSE)`.
#'
#' @param endpoints Data frame as returned by `._model_endpoints()`.
#'
#' @return `endpoints` with added columns `model_digest`, `parameter_size`,
#'   `quantization` and `server_version` (`NA` for non-Ollama models).
#'
#' @noRd
._add_model_info <- function(endpoints) {
  endpoints$model_digest <- NA_character_
  endpoints$parameter_size <- NA_character_
  endpoints$quantization <- NA_character_
  endpoints$server_version <- NA_character_
  if (!isTRUE(getOption("llmsim.record_model_info", TRUE))) return(endpoints)

  # Short timeout: an unreachable server should not delay the run
  old_timeout <- options(timeout = 5)
  on.exit(options(old_timeout), add = TRUE)

  # Parsed JSON answer of an Ollama API endpoint, or NULL if unavailable
  read_api <- function(url, endpoint) {
    tryCatch({
      con <- base::url(paste0(sub("/+$", "", url), endpoint))
      txt <- tryCatch(paste(readLines(con, warn = FALSE), collapse = "\n"),
                      finally = close(con))
      jsonlite::fromJSON(txt, simplifyVector = FALSE)
    }, error = function(e) NULL, warning = function(w) NULL)
  }

  is_ollama <- tolower(endpoints$provider) == "ollama" & !is.na(endpoints$base_url)
  for (url in unique(endpoints$base_url[is_ollama])) {
    tags <- read_api(url, "/api/tags")$models
    if (is.null(tags)) next
    rows <- which(is_ollama & endpoints$base_url == url)
    version <- read_api(url, "/api/version")$version
    if (!is.null(version)) endpoints$server_version[rows] <- as.character(version)
    tag_names <- vapply(tags, function(t) as.character(t$name), character(1))
    for (i in rows) {
      # Ollama lists untagged models with an explicit ":latest" tag
      name <- sub("^ollama/", "", endpoints$chat_name[i])
      j <- match(c(name, paste0(name, ":latest")), tag_names)
      j <- j[!is.na(j)][1]
      if (is.na(j)) next
      tag <- tags[[j]]
      as_text <- function(x) if (is.null(x)) NA_character_ else as.character(x)
      endpoints$model_digest[i] <- as_text(tag$digest)
      endpoints$parameter_size[i] <- as_text(tag$details$parameter_size)
      endpoints$quantization[i] <- as_text(tag$details$quantization_level)
    }
  }
  endpoints
}

#' Check that every model can be used before the run starts
#'
#' Creates one chat per model, as the run does before each call. For some
#' providers this contacts the server: 'ellmer' checks for Ollama and
#' LM Studio that the server is running and the model is installed. A wrong
#' model name or an unreachable server therefore stops the run before the
#' first call, before the energy tracker starts, and before the calls of
#' other models have run.
#'
#' @param models Character vector of model names (with provider prefix if
#'   given).
#' @param provider,host_url,ellmer_params,... As for `._create_chat_handle()`.
#'
#' @return `invisible(NULL)`; an error naming the model if a chat cannot be
#'   created.
#'
#' @noRd
._check_models_usable <- function(models, provider, host_url,
                                  ellmer_params = NULL, ...) {
  for (m in unique(as.character(models))) {
    tryCatch(
      ._create_chat_handle(provider = provider, model = m, host_url = host_url,
                           system_prompt = "", seed = 1L,
                           ellmer_params = ._model_params(ellmer_params, m), ...),
      error = function(e) {
        stop("Model \"", m, "\" cannot be used, so no calls were made:\n",
             conditionMessage(e), call. = FALSE)
      }
    )
  }
  invisible(NULL)
}

#' The server information of all runs as one table
#'
#' `metadata$endpoints` is one table for a single run and a list of tables
#' (one per run) for a combined result.
#'
#' @param endpoints `metadata$endpoints`, or `NULL`.
#' @param run_ids Optional run IDs (`metadata$simulation_ids`), added as
#'   column `run` for a list of tables.
#'
#' @return A data frame with one row per model and run (columns `model`,
#'   `provider`, `server_version`, `model_digest`, and `run` if given), or
#'   `NULL` if nothing is recorded.
#'
#' @noRd
._endpoint_table <- function(endpoints, run_ids = NULL) {
  if (is.null(endpoints)) return(NULL)
  tables <- if (is.data.frame(endpoints)) list(endpoints) else endpoints
  rows <- lapply(seq_along(tables), function(i) {
    t <- tables[[i]]
    if (!is.data.frame(t) || nrow(t) == 0) return(NULL)
    for (col in c("provider", "server_version", "model_digest")) {
      if (!col %in% names(t)) t[[col]] <- NA_character_
    }
    t <- t[, c("model", "provider", "server_version", "model_digest")]
    if (!is.null(run_ids) && length(run_ids) == length(tables)) t$run <- run_ids[[i]]
    t
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) NULL else do.call(rbind, rows)
}

#' Changes of server version or model files between earlier and new calls
#'
#' Compares, model by model (and provider), the server version and the
#' model digest of new calls with those of earlier calls. Only values that
#' both sides recorded are compared; providers that report neither (e.g.
#' OpenAI, Anthropic) are skipped.
#'
#' @param before,after Endpoint tables (see `._endpoint_table()`).
#'
#' @return Character vector, one line per kind of change with the models it
#'   concerns, e.g. `"ollama server version 0.12.9 before, 0.40.16 now:
#'   llama3.1:8b, gemma3:4b"`; empty if nothing changed or nothing can be
#'   compared.
#'
#' @noRd
._endpoint_changes <- function(before, after) {
  if (is.null(before) || is.null(after)) return(character(0))
  change <- character(0)
  model <- character(0)
  for (i in seq_len(nrow(after))) {
    same_model <- before$model == after$model[i] &
      (is.na(before$provider) | is.na(after$provider[i]) | before$provider == after$provider[i])
    for (field in c("server_version", "model_digest")) {
      now <- after[[field]][i]
      # A resumed run records several values as "a, b"
      earlier <- unique(unlist(strsplit(stats::na.omit(before[[field]][same_model]),
                                        ", ", fixed = TRUE)))
      if (is.na(now) || length(earlier) == 0 || now %in% earlier) next
      change <- c(change, if (field == "server_version") {
        sprintf("%s server version %s before, %s now", after$provider[i],
                paste(earlier, collapse = " and "), now)
      } else {
        sprintf("model files differ (digest %s before, %s now)",
                paste(substr(earlier, 1, 12), collapse = " and "), substr(now, 1, 12))
      })
      model <- c(model, after$model[i])
    }
  }
  vapply(unique(change), function(ch) {
    paste0(ch, ": ", paste(unique(model[change == ch]), collapse = ", "))
  }, character(1), USE.NAMES = FALSE)
}

#' Warn when new calls ran on another server version or other model files
#'
#' @param before,after Endpoint tables (see `._endpoint_table()`).
#' @param what Start of the message, e.g. `"replicate_simulation()"`.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._warn_endpoint_changes <- function(before, after, what) {
  changes <- ._endpoint_changes(before, after)
  if (length(changes) > 0) {
    warning(what, ": the new calls ran on another server version or with other ",
            "model files than the earlier calls, so their results may differ for ",
            "reasons outside the design:\n", paste0("  ", changes, collapse = "\n"),
            call. = FALSE)
  }
  invisible(NULL)
}

#' Server versions per model, as lines for summary()
#'
#' Groups the models by provider and server version; models whose provider
#' reports no version are left out. When one server version holds all models
#' of the table, they are counted instead of listed.
#'
#' @param table Endpoint table (see `._endpoint_table()`).
#'
#' @return Character vector such as `"ollama 0.40.16: llama3.1:8b, gemma3:4b"`
#'   or `"ollama 0.40.16: all 8 models"`.
#'
#' @noRd
._server_lines <- function(table) {
  if (is.null(table)) return(character(0))
  all_models <- unique(table$model)
  table <- table[!is.na(table$server_version), , drop = FALSE]
  if (nrow(table) == 0) return(character(0))
  key <- paste(table$provider, table$server_version)
  vapply(unique(key), function(k) {
    models <- unique(table$model[key == k])
    shown <- if (length(all_models) > 1 && setequal(models, all_models)) {
      paste("all", length(models), "models")
    } else {
      paste(models, collapse = ", ")
    }
    paste0(k, ": ", shown)
  }, character(1), USE.NAMES = FALSE)
}

#' Create an ellmer chat handle for a provider + model combination
#'
#' Uses `ellmer::chat()` as the generic interface. The provider and endpoint
#' of each model are resolved by `._resolve_endpoint()`; a non-`NULL`
#' endpoint is passed to ellmer as `base_url`. The seed is always set by
#' llmsim via `ellmer::params()`; a `temperature` supplied through
#' `ellmer_params` is respected.
#'
#' @param provider Character scalar identifying the default LLM backend, e.g.
#'   `"ollama"`, `"openai"`, `"anthropic"`, `"lmstudio"`, or
#'   `"openai_compatible"` for any custom OpenAI-compatible server.
#' @param model Character scalar model name, optionally prefixed with a
#'   provider (`"openai/gpt-4.1-nano"`).
#' @param host_url `NULL`, a single endpoint URL, or a named vector of URLs
#'   per model (see `._resolve_endpoint()`).
#' @param system_prompt Character vector of system instructions. An empty
#'   one (`""`) is passed on as it is, so an empty system message is sent.
#' @param seed Numeric scalar for reproducible sampling.
#' @param ellmer_params Optional list of further `ellmer::params()` values.
#' @param ... Passed on to `ellmer::chat()`.
#'
#' @return An ellmer Chat R6 object ready to receive prompts.
#'
#' @noRd
._create_chat_handle <- function(provider, model, host_url, system_prompt, seed,
                                 ellmer_params = NULL, ...) {
  endpoint <- ._resolve_endpoint(provider, model, host_url)

  # The per-call seed always wins over a seed in ellmer_params.
  ellmer_params$seed <- NULL
  all_params <- c(list(seed = seed), ellmer_params)

  args <- list(
    endpoint$chat_name,
    system_prompt = system_prompt,
    params = do.call(ellmer::params, all_params),
    ...
  )
  if (!is.null(endpoint$base_url)) {
    args$base_url <- endpoint$base_url
  }
  chat <- do.call(ellmer::chat, args)

  # Some providers (e.g. OpenAI, Anthropic) do not accept a seed. ellmer
  # would then drop it with a warning on every request, so the chat is
  # rebuilt without a seed and marked as unseeded.
  if (isFALSE(._seed_supported(chat))) {
    args$params <- do.call(ellmer::params, as.list(ellmer_params))
    chat <- do.call(ellmer::chat, args)
    attr(chat, "seed_applied") <- FALSE
  }
  chat
}

#' Which ellmer providers pass a seed on to the model
#'
#' One entry per ellmer provider class that translates the model parameters
#' itself: `TRUE` if `seed` is among the parameters it sends, `FALSE` if
#' ellmer drops the seed with a warning. Providers built on one of these
#' (e.g. Groq, vLLM and Azure OpenAI on `ProviderOpenAICompatible`) inherit
#' its entry. Taken from ellmer 0.5.0 and 0.5.2; ellmer 0.5.1 replaced
#' `ProviderGoogleGemini` by `ProviderGoogleInteractions` (Gemini) and
#' `ProviderGoogleGenerateContent` (Vertex), so all three are listed. Check
#' it after ellmer updates (see the release checklist in `package_todo.md`).
#'
#' @noRd
._seed_table <- c(
  "ellmer::ProviderOllama"                = TRUE,
  "ellmer::ProviderLMStudio"              = TRUE,
  "ellmer::ProviderOpenAICompatible"      = TRUE,
  "ellmer::ProviderGoogleGemini"          = TRUE,
  "ellmer::ProviderGoogleInteractions"    = TRUE,
  "ellmer::ProviderGoogleGenerateContent" = TRUE,
  "ellmer::ProviderMistral"               = TRUE,
  "ellmer::ProviderOpenRouter"            = TRUE,
  "ellmer::ProviderOpenAI"                = FALSE,
  "ellmer::ProviderAnthropic"             = FALSE,
  "ellmer::ProviderDeepSeek"              = FALSE,
  "ellmer::ProviderAWSBedrock"            = FALSE,
  "ellmer::ProviderDatabricks"            = FALSE,
  "ellmer::ProviderSnowflakeCortex"       = FALSE,
  "ellmer::ProviderPerplexity"            = FALSE
)

#' Check whether a chat's provider passes a seed on
#'
#' Looks up the provider's class in `._seed_table`, from the most specific
#' class to its parents (the first class with an entry decides, as in
#' ellmer's own dispatch).
#'
#' @param chat An ellmer Chat object.
#'
#' @return `TRUE` or `FALSE`, or `NA` for a provider the table does not
#'   know (the seed is then sent).
#'
#' @noRd
._seed_supported <- function(chat) {
  provider_classes <- tryCatch(class(chat$get_provider()), error = function(e) character())
  known <- intersect(provider_classes, names(._seed_table))
  if (length(known) == 0) return(NA)
  unname(._seed_table[[known[1]]])
}

#' Dispatch a prompt to an LLM and return a standardized result
#'
#' Calls `chat_structured()` on the given chat handle and wraps the
#' response in a uniform list structure. The `parsed` element contains
#' whatever `chat_structured` returns for the given schema - a scalar,
#' named vector, or list depending on the user-supplied `response_schema`.
#' Token usage and cost are captured from the chat handle after a
#' successful call.
#'
#' @param chat_handle An ellmer chat object.
#' @param prompt A single character string prompt.
#' @param response_schema An ellmer `type_object` defining the expected
#'   response structure.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{parsed}{The parsed LLM response. Structure depends on
#'       `response_schema` - could be a scalar, named vector, or list.}
#'     \item{metadata}{A list with `duration_ms`, `tokens_in`,
#'       `tokens_out`, `cost_usd`, and `failure_reason`. Token/cost values are `NA`
#'       for local providers that do not report usage.}
#'   }
#'
#' @noRd
._dispatch_llm <- function(chat_handle, prompt, response_schema) {
  tryCatch({
    start_time <- Sys.time()
    output <- chat_handle$chat_structured(
      prompt,
      type = response_schema,
      echo = "none"
    )
    end_time <- Sys.time()

    tokens_df <- chat_handle$get_tokens()
    # A response without a tracked assistant turn gives a 0-row usage
    # table; usage is then recorded as NA rather than failing the call.
    if (nrow(tokens_df) == 0) {
      tokens_in  <- NA_integer_
      tokens_out <- NA_integer_
      cost_usd   <- NA_real_
    } else {
      last_row <- tokens_df[nrow(tokens_df), ]
      tokens_in  <- as.integer(last_row$input)
      tokens_out <- as.integer(last_row$output)
      cost_usd   <- as.numeric(last_row$cost)
    }

    list(
      parsed = output,
      metadata = list(
        duration_ms   = as.numeric(difftime(end_time, start_time, units = "secs")) * 1000,
        tokens_in     = tokens_in,
        tokens_out    = tokens_out,
        cost_usd      = cost_usd,
        failure_reason = NA,
        failure_response  = ._last_response_text(chat_handle)
      )
    )
  }, error = function(e) {
    list(
      parsed   = NULL,
      metadata = list(
        duration_ms   = NA,
        tokens_in     = NA,
        tokens_out    = NA,
        cost_usd      = NA,
        failure_reason = conditionMessage(e),
        failure_response  = ._last_response_text(chat_handle),
        retryable     = ._is_retryable_condition(e),
        http_status   = if (inherits(e, "httr2_http") && is.numeric(e$status)) e$status else NA_real_,
        out_of_credit = ._is_out_of_credit(e),
        missing_key   = ._missing_key_var(e)
      )
    )
  })
}

#' Text of the model's last answer in a chat
#'
#' ellmer keeps the assistant turn in the chat even when its content could
#' not be parsed against the schema, so the raw answer is still available
#' after a failed call. Structured answers are stored as JSON content (its
#' raw string is returned), plain answers as text.
#'
#' @param chat An ellmer Chat object (or a test double).
#'
#' @return Character scalar, or `NA` if there is no assistant answer (e.g.
#'   the request itself failed).
#'
#' @noRd
._last_response_text <- function(chat) {
  tryCatch({
    turn <- chat$last_turn(role = "assistant")
    if (is.null(turn)) return(NA_character_)
    parts <- vapply(turn@contents, function(content) {
      if (inherits(content, "ellmer::ContentJson")) {
        if (length(content@string) == 1) content@string
        else as.character(jsonlite::toJSON(content@data, auto_unbox = TRUE))
      } else if (inherits(content, "ellmer::ContentText")) {
        content@text
      } else {
        NA_character_
      }
    }, character(1))
    parts <- parts[!is.na(parts)]
    if (length(parts) == 0) NA_character_ else paste(parts, collapse = "\n")
  }, error = function(e) NA_character_)
}

#' Classify whether an error condition is worth retrying
#'
#' HTTP errors raised by httr2 (which ellmer uses) carry a status code:
#' 408 (timeout), 425, 429 (rate limit), 5xx (server errors) and 529
#' (overloaded) are retryable; all other status codes (e.g. 400 bad request,
#' 401 unauthorized, 404 unknown model) are not. An account without credit
#' (`._is_out_of_credit()`) is not retryable either, although OpenAI reports
#' it as 429. Failures to reach the server at all (`httr2_failure`) are
#' retryable. For any other error the message is classified by
#' `._is_retryable_error()`.
#'
#' @param e A condition object.
#'
#' @return Logical scalar.
#'
#' @noRd
._is_retryable_condition <- function(e) {
  if (._is_out_of_credit(e)) {
    return(FALSE)
  }
  if (inherits(e, "httr2_http") && is.numeric(e$status)) {
    return(e$status %in% c(408, 425, 429, 529) || e$status >= 500)
  }
  if (inherits(e, "httr2_failure")) {
    return(TRUE)
  }
  ._is_retryable_error(conditionMessage(e))
}

#' Name of the API key variable that 'ellmer' could not find
#'
#' Without credentials, 'ellmer' looks the key up in an environment
#' variable (e.g. `OPENAI_API_KEY`) when a request is made and stops with
#' "Can't find env var ..." before any HTTP request, so the error has no
#' HTTP status (unlike a wrong key, which gives 401).
#'
#' @param e A condition object.
#'
#' @return The variable name, or `NA` for any other error.
#'
#' @noRd
._missing_key_var <- function(e) {
  # Without color codes, so the text can be matched
  msg <- gsub("\033\\[[0-9;]*m", "", conditionMessage(e))
  if (!grepl("^Can.t find env var", msg)) return(NA_character_)
  rest <- sub("^Can.t find env var", "", msg)
  var <- regmatches(rest, regexpr("[A-Z][A-Z0-9_]*", rest))
  if (length(var) == 1) var else "(unknown)"
}

#' Whether an HTTP error says that the account has no credit left
#'
#' An account without credit does not recover during a run, so such a call
#' is not retried and the run loop stops (`._run_simulation_loop()`).
#' Recognized: HTTP 402 (payment required) and HTTP 429 whose body has the
#' error code or type `insufficient_quota` (how OpenAI reports an empty
#' account). Every other 429 is a rate limit and stays retryable.
#'
#' @param e A condition object.
#'
#' @return Logical scalar.
#'
#' @noRd
._is_out_of_credit <- function(e) {
  if (!inherits(e, "httr2_http") || !is.numeric(e$status)) {
    return(FALSE)
  }
  if (e$status == 402) {
    return(TRUE)
  }
  e$status == 429 && "insufficient_quota" %in% ._http_error_codes(e)
}

#' Error code and type from the JSON body of an HTTP error
#'
#' Providers with an OpenAI-style API answer errors with
#' `{"error": {"code": ..., "type": ...}}`.
#'
#' @param e An `httr2_http` condition; its response is in `e$resp`.
#'
#' @return Character vector with the code and type found (empty if the body
#'   is missing or not of this form).
#'
#' @noRd
._http_error_codes <- function(e) {
  body <- tryCatch(
    jsonlite::fromJSON(rawToChar(e$resp$body), simplifyVector = FALSE),
    error = function(err) NULL
  )
  error_info <- if (is.list(body) && is.list(body$error)) body$error else list()
  codes <- c(error_info$code, error_info$type)
  as.character(codes[vapply(codes, function(x) is.character(x) && length(x) == 1, logical(1))])
}


# ------------------------------------------------------------------
# Retry helpers
# ------------------------------------------------------------------

#' Classify whether an error message indicates a retryable failure
#'
#' Fallback for errors without an HTTP status (see
#' `._is_retryable_condition()`). Retryable: rate limits, timeouts,
#' transient network errors, server errors. Non-retryable: auth failures,
#' invalid model, validation errors, inputs that are too long.
#'
#' @param error_msg Character scalar error message.
#'
#' @return Logical scalar.
#'
#' @noRd
._is_retryable_error <- function(error_msg) {
  msg <- tolower(error_msg)

  retryable_patterns <- c(
    "rate limit", "rate_limit", "too many requests",
    "timeout", "timed out",
    "temporary failure", "try again",
    "http (408|425|429|5[0-9]{2})", "5[0-9]{2} error",
    "server error", "internal server", "service unavailable",
    "bad gateway", "gateway timeout", "overloaded",
    "connection", "network", "refused", "unreachable",
    "llm_api_error"
  )

  any(vapply(retryable_patterns, function(p) grepl(p, msg, ignore.case = TRUE), logical(1)))
}

#' Compute exponential backoff delay
#'
#' @param attempt Integer retry attempt (1-based).
#' @param base_delay Numeric base delay in seconds.
#' @param max_delay Numeric cap on maximum delay in seconds.
#'
#' @return Numeric scalar delay in seconds.
#'
#' @noRd
._compute_backoff_delay <- function(attempt, base_delay, max_delay) {
  checkmate::assertInt(attempt, lower = 1)
  delay <- base_delay * (2 ^ (attempt - 1))
  min(delay, max_delay)
}

#' Dispatch an LLM call with retry logic
#'
#' Wraps `._dispatch_llm()` in a retry loop. Only retryable errors
#' (transient, rate-limit, timeout) are retried, with exponential backoff
#' between attempts; non-retryable errors fail immediately. Each attempt
#' uses a fresh copy of the chat, so a failed attempt does not leave its
#' prompt (or a partial answer) in the conversation history of the next one.
#' Token and cost metadata refer to the final attempt.
#'
#' @inheritParams ._dispatch_llm
#' @param max_retries Integer max number of retries per call.
#' @param backoff_base Numeric base delay in seconds for exponential backoff.
#' @param backoff_max Numeric cap on max backoff delay in seconds.
#'
#' @return Same as `._dispatch_llm()`, with `number_of_retries` added to
#'   the metadata.
#'
#' @noRd
._dispatch_with_retry <- function(chat_handle, prompt, response_schema,
                                  max_retries = 3, backoff_base = 5,
                                  backoff_max = 60) {
  fresh_chat <- function() {
    if (is.environment(chat_handle) && is.function(chat_handle$clone)) {
      chat_handle$clone()
    } else {
      chat_handle
    }
  }

  attempt <- 0
  repeat {
    result <- ._dispatch_llm(fresh_chat(), prompt, response_schema)
    failed <- is.null(result$parsed) && !is.na(result$metadata$failure_reason)
    retryable <- failed && (if (is.null(result$metadata$retryable))
      ._is_retryable_error(result$metadata$failure_reason)
    else isTRUE(result$metadata$retryable))

    if (!retryable || attempt >= max_retries) break
    attempt <- attempt + 1
    Sys.sleep(._compute_backoff_delay(attempt, backoff_base, backoff_max))
  }

  result$metadata$retryable <- NULL
  result$metadata$number_of_retries <- attempt
  result
}


#' Call a function, retrying when it throws
#'
#' Used for setting up a chat during a run: any error is retried with the
#' same exponential backoff as LLM calls, and re-thrown once `max_retries`
#' retries have failed.
#'
#' @param fn Function without arguments.
#' @inheritParams ._dispatch_with_retry
#'
#' @return The value of `fn()`.
#'
#' @noRd
._retry_on_error <- function(fn, max_retries = 3, backoff_base = 5, backoff_max = 60) {
  attempt <- 0
  repeat {
    result <- tryCatch(list(value = fn()), error = function(e) e)
    if (!inherits(result, "error")) return(result$value)
    if (attempt >= max_retries) stop(result)
    attempt <- attempt + 1
    Sys.sleep(._compute_backoff_delay(attempt, backoff_base, backoff_max))
  }
}
