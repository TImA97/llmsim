# Server versions and model files: comparison between earlier and new calls,
# and the summary lines.

endpoints_of <- function(models, providers = "ollama", versions = "0.12.9", digests = NULL) {
  data.frame(model = models, provider = providers, chat_name = models,
             base_url = "http://localhost:11434", server_version = versions,
             model_digest = if (is.null(digests)) paste0("digest_", models) else digests,
             stringsAsFactors = FALSE)
}

test_that("._endpoint_changes compares per model and skips providers without versions", {
  before <- endpoints_of(c("llama", "gpt-4.1"), providers = c("ollama", "openai"),
                         versions = c("0.12.9", NA), digests = c("aaaa", NA))
  after <- endpoints_of(c("llama", "gpt-4.1"), providers = c("ollama", "openai"),
                        versions = c("0.40.16", NA), digests = c("aaaa", NA))
  expect_equal(llmsim:::._endpoint_changes(before, after),
               "ollama server version 0.12.9 before, 0.40.16 now: llama")
  expect_length(llmsim:::._endpoint_changes(before, before), 0)
  expect_length(llmsim:::._endpoint_changes(NULL, after), 0)
  # other model files with the same server version
  pulled <- after
  pulled$server_version <- "0.12.9"
  pulled$model_digest[1] <- "bbbbbbbbbbbbbbbbbb"
  expect_match(llmsim:::._endpoint_changes(before, pulled),
               "model files differ \\(digest aaaa before, bbbbbbbbbbbb now\\): llama")
})

test_that("._endpoint_changes groups models with the same change", {
  before <- endpoints_of(c("a", "b", "c"))
  after <- endpoints_of(c("a", "b", "c"), versions = c("0.40.16", "0.40.16", "0.12.9"))
  expect_equal(llmsim:::._endpoint_changes(before, after),
               "ollama server version 0.12.9 before, 0.40.16 now: a, b")
})

test_that("._server_lines counts or lists the models per server version", {
  expect_equal(llmsim:::._server_lines(endpoints_of(c("a", "b"))), "ollama 0.12.9: all 2 models")
  mixed <- endpoints_of(c("a", "b", "gpt"), providers = c("ollama", "ollama", "openai"),
                        versions = c("0.40.16", "0.40.16", NA))
  expect_equal(llmsim:::._server_lines(mixed), "ollama 0.40.16: a, b")
  expect_length(llmsim:::._server_lines(endpoints_of("gpt", "openai", NA, NA)), 0)
  expect_length(llmsim:::._server_lines(NULL), 0)
})

test_that("._merge_endpoint_versions keeps both versions of a resumed run", {
  saved <- endpoints_of(c("a", "b"))
  current <- endpoints_of(c("a", "b"), versions = c("0.40.16", "0.12.9"))
  merged <- llmsim:::._merge_endpoint_versions(saved, current)
  expect_equal(merged$server_version, c("0.12.9, 0.40.16", "0.12.9"))
})

test_that("combine_simulations() warns when a model ran on different server versions", {
  a <- example_sim
  a$metadata$endpoints$server_version <- "0.12.9"
  b <- example_sim
  b$metadata$endpoints$server_version <- "0.40.16"
  expect_warning(llmsim::combine_simulations(a, b, names = c("old", "new")),
                 "ollama server 0.12.9 \\(old\\), 0.40.16 \\(new\\): gemma3:4b, gemma3:12b, llama3.1:8b")
  expect_no_warning(llmsim::combine_simulations(a, a))
})

test_that("summary() shows the server version, per run when combined", {
  a <- example_sim
  a$metadata$endpoints$server_version <- "0.12.9"
  out <- utils::capture.output(summary(a))
  expect_true(any(grepl("^  Server *: ollama 0.12.9: all 3 models$", out)))
  b <- a
  b$metadata$endpoints$server_version <- "0.40.16"
  out <- utils::capture.output(summary(suppressWarnings(llmsim::combine_simulations(a, b))))
  expect_equal(trimws(grep("server: ollama", out, value = TRUE)),
               c("server: ollama 0.12.9: all 3 models",
                 "server: ollama 0.40.16: all 3 models"))
})

test_that("a resumed run warns about another server version and records both", {
  dir <- withr::local_tempdir()
  version <- "0.12.9"
  n <- 0
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._add_model_info = function(endpoints) {
      endpoints$server_version <- version
      endpoints$model_digest <- "same"
      endpoints
    },
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1
      if (n == 2) stop("server gone")
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design("Rate {{item}}.", items = c("a", "b", "c"),
                                  models = "m1", system_prompt = "")
  schema <- ellmer::type_object(rating = ellmer::type_integer())
  expect_error(suppressMessages(llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE, response_schema = schema,
    checkpoint = checkpoint_options(dir = dir))), "server gone")
  expect_equal(readRDS(file.path(dir, "checkpoint.rds"))$endpoints$server_version, "0.12.9")
  version <- "0.40.16"
  expect_warning(res <- llmsim::continue_simulation(dir, verbose = FALSE),
                 "Resumed run: .*ollama server version 0.12.9 before, 0.40.16 now: m1")
  expect_equal(res$metadata$endpoints$server_version, "0.12.9, 0.40.16")
})

test_that("replicate_simulation() warns when the replication runs on another server version", {
  original <- example_sim
  original$metadata$endpoints$server_version <- "0.12.9"
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._add_model_info = function(endpoints) {
      endpoints$server_version <- "0.40.16"
      endpoints
    },
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 5L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  # example_sim brings warnings of its own (older ellmer version, prompt);
  # only the one about the server version matters here
  seen <- character()
  withCallingHandlers(
    suppressMessages(llmsim::replicate_simulation(original, iterations = 1, verbose = FALSE)),
    warning = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  expect_true(any(grepl(
    "replicate_simulation\\(\\): .*0.12.9 before, 0.40.16 now: gemma3:4b, gemma3:12b, llama3.1:8b",
    seen)))
})

test_that("._merge_endpoint_versions adds a version only once and only for models that ran", {
  saved <- endpoints_of(c("a", "b"), versions = c("0.12.9, 0.40.16", "0.12.9"))
  current <- endpoints_of(c("a", "b"), versions = "0.40.16")
  # "a" resumed again on 0.40.16: nothing new; "b" had no calls left
  merged <- llmsim:::._merge_endpoint_versions(saved, current, models = "a")
  expect_equal(merged$server_version, c("0.12.9, 0.40.16", "0.12.9"))
  # A third version is appended
  current$server_version <- "0.41.0"
  merged <- llmsim:::._merge_endpoint_versions(saved, current, models = c("a", "b"))
  expect_equal(merged$server_version, c("0.12.9, 0.40.16, 0.41.0", "0.12.9, 0.41.0"))
})

test_that("._endpoint_changes reads merged versions as several values", {
  before <- endpoints_of("a", versions = "0.12.9, 0.40.16")
  expect_length(llmsim:::._endpoint_changes(before, endpoints_of("a", versions = "0.40.16")), 0)
  expect_match(llmsim:::._endpoint_changes(before, endpoints_of("a", versions = "0.41.0")),
               "0.12.9 and 0.40.16 before, 0.41.0 now: a")
})

test_that("resuming warns only for models with calls left, and only once per version", {
  dir <- withr::local_tempdir()
  version <- "0.12.9"
  n <- 0
  stop_at <- 3
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._add_model_info = function(endpoints) {
      endpoints$server_version <- version
      endpoints$model_digest <- "same"
      endpoints
    },
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1
      if (n == stop_at) stop("server gone")
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  # m1 has two calls and finishes before the interrupt; m2 is cut off
  design <- llmsim::create_design("Rate {{item}}.", items = c("a", "b"),
                                  models = c("m1", "m2"), system_prompt = "")
  schema <- ellmer::type_object(rating = ellmer::type_integer())
  expect_error(suppressMessages(llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE, response_schema = schema,
    checkpoint = checkpoint_options(dir = dir, cleanup = FALSE))), "server gone")

  version <- "0.40.16"
  stop_at <- 4
  expect_warning(expect_error(suppressMessages(llmsim::continue_simulation(dir, verbose = FALSE)),
                              "server gone"),
                 "0.12.9 before, 0.40.16 now: m2$")
  # Same server again: no further warning, no duplicated version
  stop_at <- Inf
  expect_no_warning(res <- suppressMessages(llmsim::continue_simulation(dir, verbose = FALSE)))
  expect_equal(res$metadata$endpoints$server_version, c("0.12.9", "0.12.9, 0.40.16"))
})

test_that("rebuilding a result from a finished checkpoint keeps the recorded versions", {
  dir <- withr::local_tempdir()
  version <- "0.12.9"
  calls <- 0
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._add_model_info = function(endpoints) {
      endpoints$server_version <- version
      endpoints
    },
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      calls <<- calls + 1
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design("Rate {{item}}.", items = c("a", "b"),
                                  models = "m1", system_prompt = "")
  schema <- ellmer::type_object(rating = ellmer::type_integer())
  run <- function() llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE, response_schema = schema,
    checkpoint = checkpoint_options(dir = dir, cleanup = FALSE))
  suppressMessages(run())
  version <- "0.40.16"
  res <- suppressMessages(run())
  expect_equal(calls, 2)
  expect_equal(res$metadata$endpoints$server_version, "0.12.9")
  expect_equal(readRDS(file.path(dir, "checkpoint.rds"))$endpoints$server_version, "0.12.9")
})
