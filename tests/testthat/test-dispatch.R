# Uses mock_chat_handle() from helper-mocks.R

test_that("returns parsed result on success", {
  handle <- mock_chat_handle(success = TRUE)
  result <- llmsim:::._dispatch_llm(handle, "Rate this", NULL)

  expect_true(result$metadata$duration_ms > 0)
  expect_equal(result$metadata$tokens_in, 10L)
  expect_equal(result$metadata$tokens_out, 5L)
  expect_type(result$metadata$tokens_in, "integer")
  expect_type(result$metadata$tokens_out, "integer")
  expect_true(is.na(result$metadata$failure_reason))
})

test_that("returns NULL parsed and NA metadata on error", {
  handle <- mock_chat_handle(success = FALSE)
  result <- llmsim:::._dispatch_llm(handle, "Rate this", NULL)

  expect_null(result$parsed)
  expect_true(is.na(result$metadata$duration_ms))
  expect_true(is.na(result$metadata$tokens_in))
  expect_true(is.na(result$metadata$tokens_out))
  expect_true(is.na(result$metadata$cost_usd))
  expect_true(grepl("mock LLM error", result$metadata$failure_reason))
})

test_that("returns a list with the expected structure", {
  handle <- mock_chat_handle(success = TRUE)
  result <- llmsim:::._dispatch_llm(handle, "prompt", NULL)

  expect_type(result, "list")
  expect_named(result, c("parsed", "metadata"))
  expect_type(result$metadata, "list")
  expect_named(result$metadata, c("duration_ms", "tokens_in", "tokens_out", "cost_usd", "failure_reason", "failure_response"))
})

test_that("a 0-row get_tokens() records success with NA usage", {
  # A provider response without a tracked assistant turn yields an empty
  # usage table. Previously the success path crashed building the
  # result row and the call was mis-recorded as a failure.
  handle <- mock_chat_handle(success = TRUE)
  handle$get_tokens <- function() {
    data.frame(input = integer(0), output = integer(0), cost = numeric(0))
  }

  result <- llmsim:::._dispatch_llm(handle, "Rate this", NULL)

  expect_true(!is.null(result$parsed))
  expect_equal(result$parsed$rating, 5L)
  expect_true(is.na(result$metadata$tokens_in))
  expect_true(is.na(result$metadata$tokens_out))
  expect_true(is.na(result$metadata$cost_usd))
  expect_true(is.na(result$metadata$failure_reason))
})

test_that("lmstudio provider uses chat_lmstudio and passes the server root", {
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt, params, base_url, ...) {
      structure(list(name = name, base_url = base_url), class = "mock_chat")
    },
    .package = "ellmer"
  )

  handle <- llmsim:::._create_chat_handle(
    provider = "lmstudio",
    model = "qwen/model_name",
    host_url = "http://127.0.0.1:1234",
    system_prompt = "",
    seed = 42
  )

  expect_equal(handle$name, "lmstudio/qwen/model_name")
  # ellmer's chat_lmstudio() appends /v1 itself, so it must not be included
  expect_equal(handle$base_url, "http://127.0.0.1:1234")
})

test_that("lmstudio provider strips a trailing /v1 or slash from host_url", {
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt, params, base_url, ...) {
      structure(list(name = name, base_url = base_url), class = "mock_chat")
    },
    .package = "ellmer"
  )

  handle <- llmsim:::._create_chat_handle(
    provider = "lmstudio",
    model = "qwen/model_name",
    host_url = "http://127.0.0.1:1234/v1",
    system_prompt = "",
    seed = 42
  )

  expect_equal(handle$base_url, "http://127.0.0.1:1234")

  handle2 <- llmsim:::._create_chat_handle(
    provider = "lmstudio",
    model = "qwen/model_name",
    host_url = "http://127.0.0.1:1234/",
    system_prompt = "",
    seed = 42
  )
  expect_equal(handle2$base_url, "http://127.0.0.1:1234")
})

test_that("non-lmstudio providers pass through unchanged", {
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt, params, base_url, ...) {
      structure(list(name = name, base_url = base_url), class = "mock_chat")
    },
    .package = "ellmer"
  )

  handle <- llmsim:::._create_chat_handle(
    provider = "ollama",
    model = "gemma3:4b",
    host_url = "http://localhost:11434",
    system_prompt = "",
    seed = 42
  )

  expect_equal(handle$name, "ollama/gemma3:4b")
  expect_equal(handle$base_url, "http://localhost:11434")
})

test_that("an empty system prompt is passed on unchanged", {
  seen <- list()
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt = NULL, params, ...) {
      seen[[length(seen) + 1]] <<- list(system_prompt = system_prompt)
      structure(list(name = name), class = "mock_chat")
    },
    .package = "ellmer"
  )
  for (sp in c("", "  ", "You are a rater.")) {
    llmsim:::._create_chat_handle(provider = "ollama", model = "gemma3:4b",
                                  host_url = NULL, system_prompt = sp, seed = 1)
  }
  # Results made with an empty system prompt stay reproducible only if
  # it keeps being sent as it is
  expect_equal(seen[[1]]$system_prompt, "")
  expect_equal(seen[[2]]$system_prompt, "  ")
  expect_equal(seen[[3]]$system_prompt, "You are a rater.")
})

test_that("._create_chat_handle omits base_url when host_url is NULL", {
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt = NULL, params = NULL,
                    base_url = "NOT_PASSED", ...) {
      structure(list(name = name, base_url = base_url), class = "mock_chat")
    },
    .package = "ellmer"
  )

  # Commercial provider with NULL host_url: base_url must not be forwarded
  handle <- llmsim:::._create_chat_handle(
    provider = "openai",
    model = "gpt-4o",
    host_url = NULL,
    system_prompt = "",
    seed = 42
  )
  expect_equal(handle$base_url, "NOT_PASSED")

  # An explicit host_url is still forwarded
  handle2 <- llmsim:::._create_chat_handle(
    provider = "ollama",
    model = "llama3",
    host_url = "http://localhost:11434",
    system_prompt = "",
    seed = 42
  )
  expect_equal(handle2$base_url, "http://localhost:11434")
})

test_that("lmstudio without host_url uses LM Studio's default port", {
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt, params, base_url, ...) {
      structure(list(name = name, base_url = base_url), class = "mock_chat")
    },
    .package = "ellmer"
  )

  handle <- llmsim:::._create_chat_handle(
    provider = "lmstudio",
    model = "qwen/model_name",
    host_url = NULL,
    system_prompt = "",
    seed = 42
  )
  expect_equal(handle$name, "lmstudio/qwen/model_name")
  expect_equal(handle$base_url, "http://localhost:1234")
})

test_that("openai_compatible without host_url raises a clear error", {
  expect_error(
    llmsim:::._create_chat_handle(
      provider = "openai_compatible",
      model = "m1",
      host_url = NULL,
      system_prompt = "",
      seed = 42
    ),
    "host_url is required"
  )
})

# --- endpoint resolution for mixed providers -------------------------------

test_that("a single host_url only applies to models of the default provider", {
  ep <- llmsim:::._model_endpoints(
    c("llama3.1:8b", "ollama/gemma3:4b", "openai/gpt-4.1-nano",
      "anthropic/claude-x"),
    provider = "ollama", host_url = "http://gpu-server:11434"
  )
  expect_equal(ep$provider, c("ollama", "ollama", "openai", "anthropic"))
  expect_equal(ep$chat_name, c("ollama/llama3.1:8b", "ollama/gemma3:4b",
                               "openai/gpt-4.1-nano", "anthropic/claude-x"))
  expect_equal(ep$base_url, c("http://gpu-server:11434", "http://gpu-server:11434",
                              NA, NA))
})

test_that("host_url can be given per model", {
  ep <- llmsim:::._model_endpoints(
    c("ollama/llama3.1:8b", "lmstudio/qwen/qwen3-8b", "openai/gpt-4.1-nano"),
    provider = "openai",
    host_url = c("ollama/llama3.1:8b" = "http://gpu-server:11434",
                 "lmstudio/qwen/qwen3-8b" = "http://localhost:4321")
  )
  expect_equal(ep$chat_name, c("ollama/llama3.1:8b",
                               "lmstudio/qwen/qwen3-8b",
                               "openai/gpt-4.1-nano"))
  expect_equal(ep$base_url, c("http://gpu-server:11434",
                              "http://localhost:4321", NA))
})

test_that("a slash in a model name is only a provider prefix for known providers", {
  ep <- llmsim:::._resolve_endpoint("lmstudio", "qwen/qwen3-8b", "http://localhost:1234")
  expect_equal(ep$chat_name, "lmstudio/qwen/qwen3-8b")
  expect_equal(ep$base_url, "http://localhost:1234")

  ep2 <- llmsim:::._resolve_endpoint("openrouter", "meta-llama/llama-3-8b", NULL)
  expect_equal(ep2$chat_name, "openrouter/meta-llama/llama-3-8b")
  expect_null(ep2$base_url)
})

test_that("ollama models without host_url honor OLLAMA_BASE_URL", {
  withr::local_envvar(OLLAMA_BASE_URL = "http://remote:11434")
  ep <- llmsim:::._resolve_endpoint("openai", "ollama/llama3", NULL)
  expect_equal(ep$base_url, "http://remote:11434")
})

test_that("lmstudio honors LMSTUDIO_BASE_URL and ignores an empty variable", {
  withr::local_envvar(LMSTUDIO_BASE_URL = "http://gpu-box:1234")
  ep <- llmsim:::._resolve_endpoint("lmstudio", "qwen/qwen3-8b", NULL)
  expect_equal(ep$base_url, "http://gpu-box:1234")

  withr::local_envvar(LMSTUDIO_BASE_URL = "")
  expect_equal(llmsim:::._default_host_url("lmstudio"), "http://localhost:1234")
})

test_that("mixed-provider designs send each model to its own endpoint", {
  seen <- list()
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt = NULL, params = NULL,
                    base_url = NA_character_, ...) {
      seen[[length(seen) + 1]] <<- c(name = name, base_url = base_url)
      list()
    },
    .package = "ellmer"
  )
  testthat::local_mocked_bindings(
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.", items = "A",
    models = c("ollama/llama3", "openai/gpt-4.1-nano"), system_prompt = ""
  )
  res <- llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE, track_energy = "off",
    response_schema = ellmer::type_object(rating = ellmer::type_integer())
  )
  urls <- vapply(seen, function(x) unname(x["base_url"]), character(1))
  names_seen <- vapply(seen, function(x) unname(x["name"]), character(1))
  # One chat per model in the check before the run, then one per call
  expect_equal(names_seen, rep(c("ollama/llama3", "openai/gpt-4.1-nano"), 2))
  expect_equal(urls, rep(c("http://localhost:11434", NA), 2))
  expect_equal(res$metadata$endpoints$base_url, c("http://localhost:11434", NA))
})

test_that("host_url names must match models in the design", {
  design <- llmsim::create_design(prompt = "Rate {{item}}.", items = "A",
                                  models = "m1", system_prompt = "")
  expect_error(
    llmsim::llm_simulation(design, 1, verbose = FALSE,
                           host_url = c(m2 = "http://x:1")),
    "unknown model"
  )
  expect_error(
    llmsim::llm_simulation(design, 1, verbose = FALSE,
                           host_url = c("http://x:1", "http://y:1")),
    "named by"
  )
})

test_that("Ollama model versions are recorded from the server's model list", {
  withr::local_options(llmsim.record_model_info = TRUE)
  server <- withr::local_tempdir()
  dir.create(file.path(server, "api"))
  writeLines(jsonlite::toJSON(list(models = list(
    list(name = "llama3.1:8b", digest = "abc123",
         details = list(parameter_size = "8.0B", quantization_level = "Q4_K_M")),
    list(name = "gemma3:latest", digest = "def456", details = list())
  )), auto_unbox = TRUE), file.path(server, "api", "tags"))
  writeLines('{"version":"0.12.9"}', file.path(server, "api", "version"))
  path <- normalizePath(server, winslash = "/")
  url <- paste0("file://", if (startsWith(path, "/")) "" else "/", path)

  ep <- llmsim:::._model_endpoints(c("llama3.1:8b", "gemma3", "missing:1b", "openai/gpt-4.1"),
                                   provider = "ollama", host_url = url)
  info <- llmsim:::._add_model_info(ep)
  expect_equal(info$model_digest, c("abc123", "def456", NA, NA))
  expect_equal(info$quantization, c("Q4_K_M", NA, NA, NA))
  # The server version applies to every model of that server
  expect_equal(info$server_version, c("0.12.9", "0.12.9", "0.12.9", NA))

  # An unreachable server leaves the values missing
  ep2 <- llmsim:::._model_endpoints("llama3.1:8b", "ollama", "http://127.0.0.1:9")
  expect_true(is.na(llmsim:::._add_model_info(ep2)$model_digest))
  expect_true(is.na(llmsim:::._add_model_info(ep2)$server_version))
})

test_that("routers and OpenAI-compatible servers keep vendor prefixes in model IDs", {
  ep <- llmsim:::._resolve_endpoint("lmstudio", "openai/gpt-oss-20b")
  expect_equal(ep$chat_name, "lmstudio/openai/gpt-oss-20b")
  expect_equal(ep$base_url, "http://localhost:1234")

  ep <- llmsim:::._resolve_endpoint("openrouter", "openai/gpt-4o-mini")
  expect_equal(ep$chat_name, "openrouter/openai/gpt-4o-mini")

  ep <- llmsim:::._resolve_endpoint("openai_compatible", "deepseek/deepseek-r1",
                                    "http://vllm:8000/v1")
  expect_equal(ep$chat_name, "openai_compatible/deepseek/deepseek-r1")
  expect_equal(ep$base_url, "http://vllm:8000/v1")

  # The router's own name as prefix is removed
  ep <- llmsim:::._resolve_endpoint("openrouter", "openrouter/openai/gpt-4o-mini")
  expect_equal(ep$chat_name, "openrouter/openai/gpt-4o-mini")

  # With a direct provider, a router prefix switches to the router
  ep <- llmsim:::._resolve_endpoint("ollama", "openrouter/openai/gpt-4o-mini")
  expect_equal(ep$provider, "openrouter")
  expect_equal(ep$chat_name, "openrouter/openai/gpt-4o-mini")
  expect_null(ep$base_url)
})

test_that("a model that cannot be used stops the run before any call", {
  calls <- 0L
  local_mocked_bindings(
    ._create_chat_handle = function(provider, model, ...) {
      if (model == "missing") stop("Model \"missing\" is not installed locally.")
      list()
    },
    ._dispatch_llm = function(...) {
      calls <<- calls + 1L
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  d <- llmsim::create_design("Rate {{item}}.", items = c("a", "b"),
                             models = c("ok", "missing"), system_prompt = "")
  expect_error(
    llmsim::llm_simulation(d, iterations = 1, verbose = FALSE,
                           response_schema = ellmer::type_object(rating = ellmer::type_integer())),
    "Model \"missing\" cannot be used, so no calls were made"
  )
  expect_equal(calls, 0L)
})

test_that("a 401/403/404 at a model's first call stops the run, later ones do not", {
  http_fail <- function(status) {
    list(parsed = NULL,
         metadata = list(duration_ms = NA, tokens_in = NA, tokens_out = NA,
                         cost_usd = NA, failure_reason = paste("HTTP", status),
                         retryable = FALSE, http_status = status))
  }
  ok <- list(parsed = list(rating = 1L),
             metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                             cost_usd = 0, failure_reason = NA))
  schema <- ellmer::type_object(rating = ellmer::type_integer())
  d <- llmsim::create_design("Rate {{item}}.", items = c("a", "b"),
                             models = c("ok", "bad"), system_prompt = "")
  dir <- withr::local_tempdir()

  # First call of "bad" fails with 401: stop, rows of "ok" are saved
  n <- 0L
  local_mocked_bindings(
    ._create_chat_handle = function(provider, model, ...) list(model = model),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1L
      if (identical(chat_handle$model, "bad")) http_fail(401) else ok
    },
    .package = "llmsim"
  )
  expect_error(suppressMessages(
    llmsim::llm_simulation(d, iterations = 1, verbose = FALSE, response_schema = schema,
                           checkpoint = checkpoint_options(dir = dir))),
    "Model \"bad\" cannot be used \\(HTTP 401\\)")
  expect_equal(n, 3L)
  expect_equal(nrow(readRDS(file.path(dir, "checkpoint.rds"))$results), 2)

  # A 404 after a successful first call is kept as a failed row
  n <- 0L
  local_mocked_bindings(
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1L
      if (n == 2L) http_fail(404) else ok
    },
    .package = "llmsim"
  )
  res <- suppressWarnings(llmsim::llm_simulation(d, iterations = 1, verbose = FALSE,
                                                 response_schema = schema))
  expect_equal(nrow(res$data), 4)
  expect_equal(sum(!is.na(res$data$failure_reason)), 1)

  # Other errors at a first call (e.g. 400) do not stop the run
  local_mocked_bindings(
    ._dispatch_llm = function(chat_handle, prompt, response_schema) http_fail(400),
    .package = "llmsim"
  )
  res <- suppressWarnings(llmsim::llm_simulation(d, iterations = 1, verbose = FALSE,
                                                 response_schema = schema))
  expect_equal(nrow(res$data), 4)
  expect_false("http_status" %in% names(res$data))
})

test_that("an account without credit stops the run at any call", {
  ok <- list(parsed = list(rating = 1L),
             metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                             cost_usd = 0, failure_reason = NA))
  no_credit <- list(parsed = NULL,
                    metadata = list(duration_ms = NA, tokens_in = NA, tokens_out = NA,
                                    cost_usd = NA, retryable = FALSE, http_status = 429,
                                    out_of_credit = TRUE,
                                    failure_reason = "HTTP 429 Too Many Requests.\nYou exceeded your current quota."))
  schema <- ellmer::type_object(rating = ellmer::type_integer())
  d <- llmsim::create_design("Rate {{item}}.", items = c("a", "b"),
                             models = "m", system_prompt = "")
  dir <- withr::local_tempdir()

  # Third call: not the model's first call, the run still stops
  n <- 0L
  local_mocked_bindings(
    ._create_chat_handle = function(provider, model, ...) list(model = model),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1L
      if (n == 3L) no_credit else ok
    },
    .package = "llmsim"
  )
  expect_error(suppressMessages(
    llmsim::llm_simulation(d, iterations = 2, verbose = FALSE, response_schema = schema,
                           checkpoint = checkpoint_options(dir = dir))),
    "account used for model \"m\" has no credit left \\(HTTP 429\\).*exceeded your current quota")
  expect_equal(n, 3L)
  # The calls before are saved; the failed call is run again on resume
  expect_equal(nrow(readRDS(file.path(dir, "checkpoint.rds"))$results), 2)

  # After adding credit, the run continues from the checkpoint
  local_mocked_bindings(
    ._dispatch_llm = function(chat_handle, prompt, response_schema) ok,
    .package = "llmsim"
  )
  res <- suppressMessages(llmsim::continue_simulation(dir, verbose = FALSE))
  expect_equal(nrow(res$data), 4)
  expect_true(all(is.na(res$data$failure_reason)))
})

test_that("the variable of a missing API key is recognized", {
  # ellmer's own message (it skips instead inside tests, so it is built here)
  e <- simpleError("Can't find env var `OPENAI_API_KEY`.")
  expect_equal(llmsim:::._missing_key_var(e), "OPENAI_API_KEY")
  colored <- simpleError("Can't find env var \033[36m`ANTHROPIC_API_KEY`\033[39m.")
  expect_equal(llmsim:::._missing_key_var(colored), "ANTHROPIC_API_KEY")
  expect_true(is.na(llmsim:::._missing_key_var(simpleError("HTTP 401 Unauthorized"))))
  # Not retried
  expect_false(llmsim:::._is_retryable_condition(e))
})

test_that("a missing API key stops the run at the first call", {
  no_key <- list(parsed = NULL,
                 metadata = list(duration_ms = NA, tokens_in = NA, tokens_out = NA,
                                 cost_usd = NA, retryable = FALSE, http_status = NA_real_,
                                 missing_key = "OPENAI_API_KEY",
                                 failure_reason = "Can't find env var `OPENAI_API_KEY`."))
  n <- 0L
  local_mocked_bindings(
    ._create_chat_handle = function(provider, model, ...) list(model = model),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1L
      no_key
    },
    .package = "llmsim"
  )
  d <- llmsim::create_design("Rate {{item}}.", items = c("a", "b", "c"),
                             models = "m", system_prompt = "")
  expect_error(
    llmsim::llm_simulation(d, iterations = 2, verbose = FALSE,
                           response_schema = ellmer::type_object(rating = ellmer::type_integer())),
    "no API key was found \\(the environment variable OPENAI_API_KEY is not set\\)")
  expect_equal(n, 1L)
})
