# End-to-end tests through the real ellmer chat objects. Only the HTTP
# layer is replaced (httr2::local_mocked_responses), so these tests cover
# how llmsim builds chats, passes parameters and seeds, reads structured
# output and token usage, and handles HTTP errors.

skip_if_not_installed("httr2")

completion <- function(content, prompt_tokens = 11, completion_tokens = 3) {
  httr2::response_json(body = list(
    id = "test", object = "chat.completion", model = "test-model",
    choices = list(list(index = 0, finish_reason = "stop",
                        message = list(role = "assistant", content = content))),
    usage = list(prompt_tokens = prompt_tokens,
                 completion_tokens = completion_tokens,
                 total_tokens = prompt_tokens + completion_tokens)
  ))
}

# Records the JSON body of every request and answers with `respond(body, n)`
local_fake_server <- function(respond, env = parent.frame()) {
  requests <- list()
  httr2::local_mocked_responses(function(req) {
    body <- req$body$data
    requests[[length(requests) + 1]] <<- body
    respond(body, length(requests))
  }, env = env)
  # ellmer retries transient errors itself; keep that out of these tests
  withr::local_options(ellmer_max_tries = 1, .local_envir = env)
  # ellmer skips a test when no key is set, so a dummy key keeps these tests
  # running on machines without one (e.g. GitHub Actions); no request leaves
  # the mock
  withr::local_envvar(OPENAI_API_KEY = "test-key", .local_envir = env)
  function() requests
}

schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating from 1 to 9"),
  label = ellmer::type_enum(c("negative", "positive"))
)

design <- llmsim::create_design(
  prompt = "Rate {{item}}.",
  items = c("gift card", "jail cell"),
  models = c("model-a", "model-b"),
  system_prompt = "You are a rater."
)

test_that("seeds, parameters and prompts reach the request; responses are parsed", {
  requests <- local_fake_server(function(body, n) {
    completion('{"rating": 7, "label": "positive"}')
  })

  seeds <- c(11, 12, 13, 14, 21, 22, 23, 24)
  res <- llmsim::llm_simulation(
    design, iterations = 2, seeds = seeds, verbose = FALSE,
    provider = "openai_compatible", host_url = "http://fake-server/v1",
    response_schema = schema, track_energy = "off",
    ellmer_params = list(temperature = 0.7,
                         "model-b" = list(temperature = 0.2, max_tokens = 50))
  )
  reqs <- requests()

  expect_length(reqs, 8)
  expect_equal(vapply(reqs, function(b) b$seed, numeric(1)), seeds)
  expect_equal(vapply(reqs, function(b) b$model, character(1)),
               rep(c("model-a", "model-b"), each = 4))
  expect_equal(vapply(reqs, function(b) b$temperature, numeric(1)),
               rep(c(0.7, 0.2), each = 4))
  # ellmer sends max_tokens as max_completion_tokens to OpenAI-style APIs
  expect_null(reqs[[1]]$max_completion_tokens)
  expect_equal(reqs[[5]]$max_completion_tokens, 50)

  # The filled prompt and the system prompt are sent
  msgs <- reqs[[1]]$messages
  sent <- paste(unlist(msgs), collapse = " ")
  expect_match(sent, "You are a rater.", fixed = TRUE)
  expect_match(sent, "Rate gift card.", fixed = TRUE)

  # Structured output, typed columns, usage metadata
  expect_equal(res$data$rating, rep(7L, 8))
  expect_equal(res$data$label, rep("positive", 8))
  expect_equal(res$data$tokens_in, rep(11L, 8))
  expect_equal(res$data$tokens_out, rep(3L, 8))
  expect_equal(res$data$temperature, rep(c(0.7, 0.2), each = 4))
  expect_equal(res$data$seed, seeds)
  expect_true(all(is.na(res$data$failure_reason)))
  expect_true(all(res$data$number_of_retries == 0))
  expect_equal(res$metadata$endpoints$base_url, rep("http://fake-server/v1", 2))
})

test_that("each call starts a fresh conversation", {
  requests <- local_fake_server(function(body, n) completion('{"rating": 1, "label": "negative"}'))
  llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE,
    provider = "openai_compatible", host_url = "http://fake-server/v1",
    response_schema = schema, track_energy = "off"
  )
  n_messages <- vapply(requests(), function(b) length(b$messages), integer(1))
  # system prompt + one user message, never earlier turns
  expect_true(all(n_messages == 2))
})

test_that("an empty system prompt is sent as an empty system message", {
  requests <- local_fake_server(function(body, n) {
    completion('{"rating": 7, "label": "positive"}')
  })
  no_system <- llmsim::create_design(
    prompt = "Rate {{item}}.", items = "gift card",
    models = "model-a", system_prompt = ""
  )
  res <- llmsim::llm_simulation(
    no_system, iterations = 1, verbose = FALSE,
    provider = "openai_compatible", host_url = "http://fake-server/v1",
    response_schema = schema, track_energy = "off"
  )
  # The example data and earlier results were made this way; changing it
  # would change the model's input for some chat templates
  messages <- requests()[[1]]$messages
  expect_length(messages, 2)
  expect_equal(messages[[1]]$role, "system")
  expect_equal(messages[[1]]$content, "")
  expect_equal(messages[[2]]$role, "user")
  # The result still records the (empty) system prompt of the design
  expect_equal(as.character(res$data$system_prompt), "")
})

test_that("transient HTTP errors are retried and permanent ones are not", {
  requests <- local_fake_server(function(body, n) {
    if (body$model == "model-a" && n == 1) {
      httr2::response(status_code = 503, body = charToRaw("{}"),
                      headers = list("Content-Type" = "application/json"))
    } else if (body$model == "model-b") {
      # 400 is permanent but no configuration error, so the run goes on
      httr2::response(status_code = 400,
                      body = charToRaw('{"error": {"message": "Invalid request"}}'),
                      headers = list("Content-Type" = "application/json"))
    } else {
      completion('{"rating": 5, "label": "positive"}')
    }
  })
  expect_warning(
    res <- llmsim::llm_simulation(
      design, iterations = 1, verbose = FALSE,
      provider = "openai_compatible", host_url = "http://fake-server/v1",
      response_schema = schema, track_energy = "off",
      retry = retry_options(max_retries = 2, backoff_base = 0, backoff_max = 0)),
    "2 of 4 LLM calls failed"
  )

  a <- res$data[res$data$model == "model-a", ]
  b <- res$data[res$data$model == "model-b", ]
  expect_equal(a$number_of_retries, c(1, 0))
  expect_equal(a$rating, c(5L, 5L))
  expect_true(all(b$number_of_retries == 0))
  expect_true(all(is.na(b$rating)))
  expect_match(b$failure_reason[1], "400")
  # 1 failed + 1 retried + 1 ok for model-a, one attempt per call for model-b
  expect_length(requests(), 5)
})

test_that("malformed JSON from the model is recorded as a failure", {
  local_fake_server(function(body, n) completion("not json at all"))
  expect_warning(
    res <- llmsim::llm_simulation(
      design, iterations = 1, verbose = FALSE,
      provider = "openai_compatible", host_url = "http://fake-server/v1",
      response_schema = schema, track_energy = "off",
      retry = retry_options(max_retries = 0)
    ),
    "4 of 4 LLM calls failed"
  )
  expect_true(all(is.na(res$data$rating)))
  expect_type(res$data$rating, "integer")
  expect_true(all(!is.na(res$data$failure_reason)))
  # The model's answer is kept for inspection
  expect_equal(res$data$failure_response, rep("not json at all", 4))
})

test_that("raw responses are kept only for invalid answers", {
  local_fake_server(function(body, n) {
    if (n == 1) completion('{"rating": "seven", "label": "positive"}')
    else completion('{"rating": 4, "label": "negative"}')
  })
  expect_warning(
    res <- llmsim::llm_simulation(
      design, iterations = 1, verbose = FALSE,
      provider = "openai_compatible", host_url = "http://fake-server/v1",
      response_schema = schema, track_energy = "off",
      retry = retry_options(max_retries = 0)
    ),
    "1 of 4 LLM calls failed"
  )
  expect_match(res$data$failure_response[1], '"seven"', fixed = TRUE)
  expect_true(all(is.na(res$data$failure_response[-1])))
  expect_type(res$data$failure_response, "character")
})

test_that("no raw response is recorded when the request itself fails", {
  local_fake_server(function(body, n) {
    httr2::response(status_code = 400, body = charToRaw("{}"),
                    headers = list("Content-Type" = "application/json"))
  })
  res <- suppressWarnings(llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE,
    provider = "openai_compatible", host_url = "http://fake-server/v1",
    response_schema = schema, track_energy = "off",
    retry = retry_options(max_retries = 0)
  ))
  expect_true(all(is.na(res$data$failure_response)))
})

test_that("a 401 at a model's first call stops the run through ellmer", {
  requests <- local_fake_server(function(body, n) {
    if (body$model == "model-b") {
      httr2::response(status_code = 401,
                      body = charToRaw('{"error": {"message": "Invalid API key"}}'),
                      headers = list("Content-Type" = "application/json"))
    } else {
      completion('{"rating": 5, "label": "positive"}')
    }
  })
  expect_error(
    llmsim::llm_simulation(
      design, iterations = 1, verbose = FALSE,
      provider = "openai_compatible", host_url = "http://fake-server/v1",
      response_schema = schema, track_energy = "off",
      retry = retry_options(max_retries = 0)),
    "Model \"model-b\" cannot be used \\(HTTP 401\\)"
  )
  # both calls of model-a, then the first call of model-b
  expect_length(requests(), 3)
})

test_that("an empty OpenAI account stops the run without retries through ellmer", {
  dir <- withr::local_tempdir()
  requests <- local_fake_server(function(body, n) {
    if (n == 2) {
      httr2::response(status_code = 429,
                      body = charToRaw(paste0(
                        '{"error": {"message": "You exceeded your current quota, please ',
                        'check your plan and billing details. For more information, read ',
                        'the docs.", "type": "insufficient_quota", "code": "insufficient_quota"}}')),
                      headers = list("Content-Type" = "application/json"))
    } else {
      completion('{"rating": 5, "label": "positive"}')
    }
  })
  expect_error(suppressMessages(
    llmsim::llm_simulation(
      design, iterations = 1, verbose = FALSE,
      provider = "openai_compatible", host_url = "http://fake-server/v1",
      response_schema = schema, track_energy = "off",
      checkpoint = checkpoint_options(dir = dir),
      retry = retry_options(max_retries = 3, backoff_base = 0, backoff_max = 0))),
    "model \"model-a\" has no credit left \\(HTTP 429\\)"
  )
  # The quota error is not retried, and the run stops at it
  expect_length(requests(), 2)
  expect_equal(nrow(readRDS(file.path(dir, "checkpoint.rds"))$results), 1)
})

test_that("a rate-limit 429 is still retried through ellmer", {
  requests <- local_fake_server(function(body, n) {
    if (n == 1) {
      httr2::response(status_code = 429,
                      body = charToRaw('{"error": {"message": "Rate limit reached.", "code": "rate_limit_exceeded"}}'),
                      headers = list("Content-Type" = "application/json"))
    } else {
      completion('{"rating": 5, "label": "positive"}')
    }
  })
  res <- llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE,
    provider = "openai_compatible", host_url = "http://fake-server/v1",
    response_schema = schema, track_energy = "off",
    retry = retry_options(max_retries = 2, backoff_base = 0, backoff_max = 0))
  expect_equal(res$data$number_of_retries, c(1, 0, 0, 0))
  expect_true(all(is.na(res$data$failure_reason)))
})

test_that("the warning after a run shows the provider's explanation of HTTP errors", {
  local_fake_server(function(body, n) {
    httr2::response(status_code = 400,
                    body = charToRaw('{"error": {"message": "Invalid schema. See the docs."}}'),
                    headers = list("Content-Type" = "application/json"))
  })
  expect_warning(
    llmsim::llm_simulation(
      design, iterations = 1, verbose = FALSE,
      provider = "openai_compatible", host_url = "http://fake-server/v1",
      response_schema = schema, track_energy = "off",
      retry = retry_options(max_retries = 0)),
    "HTTP 400 Bad Request. Invalid schema. \\(4x\\)"
  )
})

# --- LM Studio through ellmer's own chat_lmstudio() ------------------------

lmstudio_design <- function(models = "qwen/qwen3-8b") {
  llmsim::create_design(
    prompt = "Rate {{item}}.", items = "gift card",
    models = models, system_prompt = "You are a rater."
  )
}

# Answers the model-list requests chat_lmstudio() makes at chat creation
# (has_lmstudio() and models_lmstudio()) plus the chat request, recording
# URLs and bodies.
local_lmstudio_server <- function(model_ids, env = parent.frame()) {
  seen <- list()
  httr2::local_mocked_responses(function(req) {
    seen[[length(seen) + 1]] <<- list(url = req$url, body = req$body$data)
    if (grepl("/v1/models$", req$url)) {
      return(httr2::response_json(body = list(
        object = "list",
        data = lapply(model_ids, function(id) list(id = id))
      )))
    }
    completion('{"rating": 7, "label": "positive"}')
  }, env = env)
  withr::local_envvar(LMSTUDIO_API_KEY = "", .local_envir = env)
  withr::local_options(ellmer_max_tries = 1, .local_envir = env)
  function() seen
}

test_that("lmstudio runs end to end through ellmer's chat_lmstudio()", {
  seen <- local_lmstudio_server("qwen/qwen3-8b")

  res <- llmsim::llm_simulation(
    lmstudio_design(), iterations = 1, seeds = 42, verbose = FALSE,
    provider = "lmstudio", host_url = "http://localhost:1234",
    response_schema = schema, track_energy = "off"
  )
  reqs <- seen()
  urls <- vapply(reqs, function(r) r$url, character(1))

  # Two model-list requests per chat creation (server check + model list):
  # once in the model check before the run, once for the call, then the
  # chat; ellmer appends /v1 itself, exactly once.
  expect_length(reqs, 5)
  expect_true(all(grepl("^http://localhost:1234/v1/", urls, fixed = FALSE)))
  expect_false(any(grepl("/v1/v1|1234//", urls)))
  expect_equal(sub("^http://localhost:1234/v1/", "", urls),
               c("models", "models", "models", "models", "chat/completions"))

  chat_req <- reqs[[5]]$body
  expect_equal(chat_req$seed, 42)
  expect_equal(chat_req$model, "qwen/qwen3-8b")

  expect_equal(res$data$rating, 7L)
  expect_equal(res$data$label, "positive")
  expect_true(is.na(res$data$failure_reason))
  # The endpoint is stored as the user gave it (without /v1)
  expect_equal(res$metadata$endpoints$base_url, "http://localhost:1234")
})

test_that("an unknown LM Studio model stops the run before the first call", {
  seen <- local_lmstudio_server("qwen/qwen3-8b")

  expect_error(
    suppressMessages(llmsim::llm_simulation(
      lmstudio_design(models = "not/loaded-model"), iterations = 1,
      verbose = FALSE,
      provider = "lmstudio", host_url = "http://localhost:1234",
      response_schema = schema, track_energy = "off",
      retry = retry_options(max_retries = 0)
    )),
    "not available in LM Studio"
  )
  # Only the model list was requested - no chat completion was made
  urls <- vapply(seen(), function(r) r$url, character(1))
  expect_false(any(grepl("chat/completions", urls)))
})
