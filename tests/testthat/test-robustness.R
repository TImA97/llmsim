# Tests for result integrity: schema handling, checkpoint safety, resume
# position, interrupts and credential handling.

rating_schema <- ellmer::type_object(rating = ellmer::type_integer("Rating"))

small_design <- function(items = c("A", "B", "C"), models = "m1") {
  llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = items,
    models = models,
    system_prompt = "You are a rater."
  )
}

ok_meta <- list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                cost_usd = 0, failure_reason = NA)

# Mock dispatch returning `parsed` for every call (or calling it as a
# function of the call number).
local_mock_dispatch <- function(parsed, env = parent.frame()) {
  n <- 0
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1
      p <- if (is.function(parsed)) parsed(n) else parsed
      list(parsed = p, metadata = ok_meta)
    },
    .package = "llmsim",
    .env = env
  )
}

# --- schema fields --------------------------------------------------------

test_that("enum, array, nested and optional fields give one typed row per call", {
  schema <- ellmer::type_object(
    rating = ellmer::type_integer(),
    label  = ellmer::type_enum(c("pos", "neg")),
    tags   = ellmer::type_array(ellmer::type_string()),
    detail = ellmer::type_object(score = ellmer::type_number()),
    note   = ellmer::type_string(required = FALSE)
  )
  local_mock_dispatch(list(rating = 3L, label = "pos", tags = c("x", "y"),
                           detail = list(score = 0.5), note = NULL))

  res <- llmsim::llm_simulation(small_design(), iterations = 2,
                                response_schema = schema, verbose = FALSE)

  expect_equal(nrow(res$data), 6)
  expect_type(res$data$rating, "integer")
  expect_type(res$data$label, "character")
  expect_equal(res$data$tags[1], '["x","y"]')
  expect_equal(res$data$detail[1], '{"score":0.5}')
  expect_true(all(is.na(res$data$note)))
  expect_type(res$data$note, "character")
  expect_true(all(is.na(res$data$failure_reason)))

  # The schema can be described for the hash and the simulation archive
  path <- withr::local_tempfile(fileext = ".tar.gz")
  expect_no_error(llmsim::archive_simulation(res, path))
})

test_that("failed calls give typed NA columns", {
  schema <- ellmer::type_object(rating = ellmer::type_integer(),
                                label = ellmer::type_string())
  row <- llmsim:::._extract_schema_fields(NULL, schema)
  expect_identical(row$rating, NA_integer_)
  expect_identical(row$label, NA_character_)
})

test_that("values of the wrong type become NA and are reported", {
  local_mock_dispatch(function(n) list(rating = if (n == 2) "seven" else 4L))

  expect_warning(
    res <- llmsim::llm_simulation(small_design(), iterations = 1,
                                  response_schema = rating_schema, verbose = FALSE),
    "1 of 3 LLM calls failed.*could not convert 'seven'"
  )

  expect_type(res$data$rating, "integer")
  expect_equal(res$data$rating, c(4L, NA, 4L))
  expect_match(res$data$failure_reason[2], "Field 'rating'.*'seven'")
  expect_true(is.na(res$data$failure_reason[1]))
})

test_that("integer-valued numbers and numeric strings are accepted for integer fields", {
  schema <- ellmer::type_object(rating = ellmer::type_integer())
  expect_identical(llmsim:::._extract_schema_fields(list(rating = 4), schema)$rating, 4L)
  expect_identical(llmsim:::._extract_schema_fields(list(rating = "4"), schema)$rating, 4L)
  row <- llmsim:::._extract_schema_fields(list(rating = 4.5), schema)
  expect_identical(row$rating, NA_integer_)
  expect_length(attr(row, "problems"), 1)
})

test_that("schema fields that clash with result or factor columns are rejected", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}} in {{tone}}.", items = "A", models = "m1",
    system_prompt = "", factors = list(tone = c("a", "b"))
  )
  expect_error(
    llmsim::llm_simulation(design, 1, verbose = FALSE,
                           response_schema = ellmer::type_object(seed = ellmer::type_integer())),
    "seed"
  )
  expect_error(
    llmsim::llm_simulation(design, 1, verbose = FALSE,
                           response_schema = ellmer::type_object(tone = ellmer::type_string())),
    "tone"
  )
})

test_that("schema descriptions include enum values, array items and object fields", {
  schema <- ellmer::type_object(
    label = ellmer::type_enum(c("pos", "neg")),
    tags = ellmer::type_array(ellmer::type_string()),
    detail = ellmer::type_object(score = ellmer::type_number())
  )
  desc <- llmsim:::._describe_response_schema(schema)
  expect_equal(desc$fields$label$values, c("pos", "neg"))
  expect_equal(desc$fields$tags$items$type, "string")
  expect_equal(desc$fields$detail$fields$score$type, "number")
  expect_no_error(jsonlite::toJSON(desc, auto_unbox = TRUE))

  # Changing enum levels changes the description (and the checkpoint hash)
  schema2 <- ellmer::type_object(
    label = ellmer::type_enum(c("pos", "neutral")),
    tags = ellmer::type_array(ellmer::type_string()),
    detail = ellmer::type_object(score = ellmer::type_number())
  )
  expect_false(identical(desc, llmsim:::._describe_response_schema(schema2)))
})

# --- checkpoint safety ----------------------------------------------------

test_that("cleanup removes only checkpoint files and keeps other files", {
  dir <- withr::local_tempdir()
  writeLines("keep me", file.path(dir, "notes.txt"))
  local_mock_dispatch(list(rating = 1L))

  llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                         response_schema = rating_schema,
                         checkpoint = checkpoint_options(dir = dir))

  expect_true(file.exists(file.path(dir, "notes.txt")))
  expect_false(file.exists(file.path(dir, "checkpoint.rds")))
})

test_that("cleanup removes the checkpoint directory when it is left empty", {
  dir <- file.path(withr::local_tempdir(), "ckpt")
  local_mock_dispatch(list(rating = 1L))

  llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                         response_schema = rating_schema,
                         checkpoint = checkpoint_options(dir = dir))

  expect_false(dir.exists(dir))
})

test_that("an error after the loop keeps the complete checkpoint", {
  dir <- withr::local_tempdir()
  local_mock_dispatch(list(rating = 1L))
  local_mocked_bindings(._slim_factor_levels = function(...) stop("boom"),
                        .package = "llmsim")

  expect_error(
    llmsim::llm_simulation(small_design(), iterations = 2, verbose = FALSE,
                           response_schema = rating_schema,
                           checkpoint = checkpoint_options(dir = dir)),
    "boom"
  )
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  expect_equal(nrow(ckpt$results), 6)
  expect_equal(ckpt$seed_idx, 7)
})

test_that("an error after a call was stored resumes without repeating that call", {
  dir <- withr::local_tempdir()
  seeds <- 101:106
  fail_after <- 3
  n_delay <- 0
  local_mock_dispatch(function(n) list(rating = n))
  local_mocked_bindings(
    ._apply_delay = function(seconds) {
      n_delay <<- n_delay + 1
      if (n_delay == fail_after) stop("disk full")
    },
    .package = "llmsim"
  )

  expect_error(
    suppressMessages(llmsim::llm_simulation(
      small_design(), iterations = 2, verbose = FALSE, seeds = seeds,
      response_schema = rating_schema,
      checkpoint = checkpoint_options(dir = dir))),
    "disk full"
  )
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  expect_equal(nrow(ckpt$results), 3)
  expect_equal(ckpt$seed_idx, 4)

  fail_after <- Inf
  res <- llmsim::continue_simulation(dir, verbose = FALSE)
  expect_equal(nrow(res$data), 6)
  expect_equal(res$data$seed, seeds)
})

test_that("a user interrupt saves completed calls to the checkpoint", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = local({
      n <- 0
      function(chat_handle, prompt, response_schema) {
        n <<- n + 1
        if (n == 3) {
          signalCondition(structure(class = c("interrupt", "condition"),
                                    list(message = "", call = NULL)))
        }
        list(parsed = list(rating = 1L), metadata = ok_meta)
      }
    }),
    .package = "llmsim"
  )

  # The resume hint is shown even with verbose = FALSE
  expect_message(
    out <- tryCatch(
      llmsim::llm_simulation(small_design(), iterations = 2, verbose = FALSE,
                             response_schema = rating_schema,
                             checkpoint = checkpoint_options(dir = dir)),
      interrupt = function(cond) "interrupted"
    ),
    "2 of 6 calls saved to checkpoint"
  )
  expect_identical(out, "interrupted")
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  expect_equal(nrow(ckpt$results), 2)
  expect_equal(ckpt$seed_idx, 3)
})

test_that("an inconsistent checkpoint is rejected on load", {
  dir <- withr::local_tempdir()
  llmsim:::._save_checkpoint(data.frame(x = 1:2), 1:5, 5, "hash", dir)
  expect_error(llmsim:::._load_checkpoint(dir, "hash"), "inconsistent")
})

test_that("a checkpoint records the versions the calls were made with", {
  dir <- withr::local_tempdir()
  local_mock_dispatch(function(n) list(rating = n))
  llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                         response_schema = rating_schema,
                         checkpoint = checkpoint_options(dir = dir, cleanup = FALSE))
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  expect_equal(ckpt$llmsim_version, as.character(utils::packageVersion("llmsim")))
  expect_equal(ckpt$ellmer_version, as.character(utils::packageVersion("ellmer")))
})

test_that("resuming across an ellmer version warns and records both versions", {
  dir <- withr::local_tempdir()
  local_mock_dispatch(function(n) list(rating = n))
  suppressWarnings(llmsim::llm_simulation(
    small_design(), iterations = 2, verbose = FALSE,
    response_schema = rating_schema,
    checkpoint = checkpoint_options(dir = dir, cleanup = FALSE)))
  # Pretend the run stopped after 3 calls made with old llmsim/ellmer
  # versions, so the resume adds calls made with the installed ones
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  ckpt$results <- ckpt$results[1:3, ]
  ckpt$seed_idx <- 4
  ckpt$llmsim_version <- "0.0.0.1"
  ckpt$ellmer_version <- "0.0.0.2"
  saveRDS(ckpt, file.path(dir, "checkpoint.rds"))

  warnings_seen <- character()
  res <- withCallingHandlers(
    suppressMessages(llmsim::llm_simulation(
      small_design(), iterations = 2, verbose = FALSE,
      response_schema = rating_schema,
      checkpoint = checkpoint_options(dir = dir, cleanup = FALSE))),
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_match(paste(warnings_seen, collapse = " | "),
               "checkpoint was written with llmsim 0\\.0\\.0\\.1")
  expect_match(paste(warnings_seen, collapse = " | "),
               "checkpoint was written with ellmer 0\\.0\\.0\\.2")
  expect_equal(res$metadata$ellmer_version,
               c("0.0.0.2", as.character(utils::packageVersion("ellmer"))))
  expect_equal(res$metadata$package_version,
               c("0.0.0.1", as.character(utils::packageVersion("llmsim"))))
})

# Runs a small design to completion, keeps the checkpoint and rewrites its
# versions (and optionally cuts it back to `keep` calls); returns the folder.
versioned_checkpoint <- function(ellmer_version, keep = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  suppressWarnings(llmsim::llm_simulation(
    small_design(), iterations = 2, verbose = FALSE,
    response_schema = rating_schema,
    checkpoint = checkpoint_options(dir = dir, cleanup = FALSE)))
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  if (!is.null(keep)) {
    ckpt$results <- ckpt$results[seq_len(keep), ]
    ckpt$seed_idx <- keep + 1
  }
  ckpt$ellmer_version <- ellmer_version
  saveRDS(ckpt, file.path(dir, "checkpoint.rds"))
  dir
}

resume_warnings <- function(dir) {
  seen <- character()
  res <- withCallingHandlers(
    suppressMessages(llmsim::llm_simulation(
      small_design(), iterations = 2, verbose = FALSE,
      response_schema = rating_schema,
      checkpoint = checkpoint_options(dir = dir, cleanup = FALSE))),
    warning = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(result = res, warnings = seen)
}

test_that("a second resume keeps the versions recorded by earlier sessions", {
  local_mock_dispatch(function(n) list(rating = n))
  installed <- as.character(utils::packageVersion("ellmer"))
  # A first resume already recorded the old and the installed version
  dir <- versioned_checkpoint(c("0.0.0.2", installed), keep = 3)
  out <- resume_warnings(dir)
  # Nothing new to report, but the old version is not forgotten
  expect_false(any(grepl("checkpoint was written with ellmer", out$warnings)))
  expect_equal(out$result$metadata$ellmer_version, c("0.0.0.2", installed))
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  expect_equal(ckpt$ellmer_version, c("0.0.0.2", installed))
})

test_that("a complete checkpoint from an older version adds no version", {
  local_mock_dispatch(function(n) list(rating = n))
  dir <- versioned_checkpoint("0.0.0.2")
  out <- resume_warnings(dir)
  # No new calls are made, so nothing is mixed
  expect_false(any(grepl("mixes calls", out$warnings)))
  expect_equal(out$result$metadata$ellmer_version, "0.0.0.2")
})

test_that("summary shows each recorded version once in one line", {
  local_mock_dispatch(function(n) list(rating = n))
  res <- llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                                response_schema = rating_schema)
  res$metadata$package_version <- c("0.0.9", "0.1.0")
  res$metadata$ellmer_version <- c("0.4.0", "0.5.0")
  out <- capture.output(summary(res))
  pkg_lines <- grep("Package +:", out, value = TRUE)
  expect_length(pkg_lines, 1)
  expect_match(pkg_lines, "llmsim 0.0.9, 0.1.0; ellmer 0.4.0, 0.5.0", fixed = TRUE)
})

test_that("an old checkpoint without version elements resumes without warning", {
  dir <- withr::local_tempdir()
  local_mock_dispatch(function(n) list(rating = n))
  suppressWarnings(llmsim::llm_simulation(
    small_design(), iterations = 1, verbose = FALSE,
    response_schema = rating_schema,
    checkpoint = checkpoint_options(dir = dir, cleanup = FALSE)))
  # Simulate a checkpoint written before versions were recorded
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  ckpt$llmsim_version <- NULL
  ckpt$ellmer_version <- NULL
  saveRDS(ckpt, file.path(dir, "checkpoint.rds"))

  res <- expect_warning(
    suppressMessages(llmsim::llm_simulation(
      small_design(), iterations = 1, verbose = FALSE,
      response_schema = rating_schema,
      checkpoint = checkpoint_options(dir = dir, cleanup = FALSE))),
    NA
  )
  expect_identical(res$metadata$ellmer_version,
                   as.character(utils::packageVersion("ellmer")))
})

test_that("re-running a finished run with a kept checkpoint makes no new calls", {
  dir <- withr::local_tempdir()
  calls <- 0
  local_mock_dispatch(function(n) { calls <<- n; list(rating = 1L) })
  first <- llmsim::llm_simulation(small_design(), iterations = 2, verbose = FALSE,
                                  response_schema = rating_schema,
                                  checkpoint = checkpoint_options(dir = dir, cleanup = FALSE))
  expect_equal(calls, 6)

  expect_message(
    second <- llmsim::llm_simulation(small_design(), iterations = 2,
                                     response_schema = rating_schema,
                                     checkpoint = checkpoint_options(dir = dir, cleanup = FALSE)),
    "All 6 calls are already saved"
  )
  expect_equal(calls, 6)
  expect_equal(second$data$rating, first$data$rating)
  expect_equal(second$data$seed, first$data$seed)
})

# --- credentials ----------------------------------------------------------

test_that("values passed through ... are not stored in the result", {
  dir <- withr::local_tempdir()
  local_mock_dispatch(list(rating = 1L))

  res <- llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                                response_schema = rating_schema,
                                api_key = "sk-SECRET-123")
  stored <- paste(deparse(res$metadata$call), collapse = " ")
  expect_false(grepl("SECRET", stored))
  expect_true("api_key" %in% names(res$metadata$call))

  # Resuming passes ... through do.call(), which would otherwise embed values
  local_mocked_bindings(._apply_delay = function(seconds) stop("halt"),
                        .package = "llmsim")
  expect_error(suppressMessages(llmsim::llm_simulation(
    small_design(), iterations = 1, verbose = FALSE,
    response_schema = rating_schema,
    checkpoint = checkpoint_options(dir = dir))), "halt")
  local_mocked_bindings(._apply_delay = function(seconds) NULL, .package = "llmsim")
  res2 <- llmsim::continue_simulation(dir, verbose = FALSE, api_key = "sk-SECRET-456")
  expect_false(grepl("SECRET", paste(deparse(res2$metadata$call), collapse = " ")))

  path <- withr::local_tempfile(fileext = ".tar.gz")
  llmsim::archive_simulation(res2, path)
  exdir <- withr::local_tempdir()
  utils::untar(path, exdir = exdir)
  for (f in list.files(exdir, recursive = TRUE, full.names = TRUE)) {
    content <- if (grepl("\\.rds$", f)) {
      paste(deparse(readRDS(f)), collapse = " ")
    } else {
      paste(readLines(f, warn = FALSE), collapse = " ")
    }
    expect_false(grepl("SECRET", content), info = f)
  }
})

# --- seeds ----------------------------------------------------------------

test_that("seeds of the wrong length or non-integer seeds fail before any call", {
  called <- FALSE
  local_mocked_bindings(._dispatch_llm = function(...) { called <<- TRUE },
                        .package = "llmsim")
  expect_error(
    llmsim::llm_simulation(small_design(), iterations = 2, seeds = 1:5,
                           response_schema = rating_schema, verbose = FALSE),
    "expected 6"
  )
  expect_error(
    llmsim::llm_simulation(small_design(), iterations = 1, seeds = c(1.5, 2, 3),
                           response_schema = rating_schema, verbose = FALSE),
    "seeds"
  )
  expect_false(called)
})

test_that("providers without seed support get no seed and are reported", {
  local_mocked_bindings(
    ._create_chat_handle = function(provider, model, ...) {
      structure(list(), seed_applied = if (model == "cloud") FALSE else NULL)
    },
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L), metadata = ok_meta)
    },
    .package = "llmsim"
  )
  expect_warning(
    res <- llmsim::llm_simulation(small_design(models = c("local", "cloud")),
                                  iterations = 1, verbose = FALSE,
                                  response_schema = rating_schema),
    "cloud.*does not support seeds"
  )
  expect_false(anyNA(res$data$seed[res$data$model == "local"]))
  expect_true(all(is.na(res$data$seed[res$data$model == "cloud"])))
})

test_that("seed support is detected from the ellmer provider", {
  withr::local_envvar(OPENAI_API_KEY = "test-key")
  openai <- llmsim:::._create_chat_handle("openai", "gpt-4.1-nano", NULL, "", 1)
  expect_false(attr(openai, "seed_applied"))
  compatible <- llmsim:::._create_chat_handle("openai_compatible", "m",
                                              "http://localhost:1/v1", "", 1)
  expect_null(attr(compatible, "seed_applied"))
  expect_true(llmsim:::._seed_supported(compatible))
})

test_that("seed support is looked up from the most specific provider class", {
  # A chat whose provider has the given class vector
  fake_chat <- function(classes) {
    provider <- structure(list(), class = classes)
    list(get_provider = function() provider)
  }
  # Providers built on an OpenAI-compatible provider inherit its entry
  expect_true(llmsim:::._seed_supported(
    fake_chat(c("ellmer::ProviderGroq", "ellmer::ProviderOpenAICompatible"))))
  # The most specific class with an entry decides
  expect_false(llmsim:::._seed_supported(
    fake_chat(c("ellmer::ProviderDeepSeek", "ellmer::ProviderOpenAICompatible"))))
  # Google's provider classes from ellmer 0.5.1 on (Gemini and Vertex)
  expect_true(llmsim:::._seed_supported(fake_chat(c(
    "ellmer::ProviderGoogleInteractions", "ellmer::ProviderGoogle", "ellmer::Provider"))))
  expect_true(llmsim:::._seed_supported(fake_chat(c(
    "ellmer::ProviderGoogleGenerateContent", "ellmer::ProviderGoogle", "ellmer::Provider"))))
  # Providers the table does not know, or a provider that cannot be read:
  # unknown, so the seed is sent
  expect_identical(llmsim:::._seed_supported(fake_chat("some::OtherProvider")), NA)
  expect_identical(llmsim:::._seed_supported(
    list(get_provider = function() stop("no provider"))), NA)
})

test_that("real ellmer chats get the seed support of their provider", {
  withr::local_envvar(OPENAI_API_KEY = "test-key", ANTHROPIC_API_KEY = "test-key",
                      GROQ_API_KEY = "test-key", MISTRAL_API_KEY = "test-key",
                      VLLM_API_KEY = "test-key")
  expect_false(llmsim:::._seed_supported(ellmer::chat_openai(model = "m")))
  expect_false(llmsim:::._seed_supported(ellmer::chat_anthropic(model = "m")))
  expect_true(llmsim:::._seed_supported(ellmer::chat_groq(model = "m")))
  expect_true(llmsim:::._seed_supported(ellmer::chat_mistral(model = "m")))
  expect_true(llmsim:::._seed_supported(
    ellmer::chat_vllm(base_url = "http://localhost:1", model = "m")))
})

# --- stored chat options ----------------------------------------------------

test_that("non-secret ... options are stored, hashed and reused on resume", {
  dir <- withr::local_tempdir()
  seen <- list()
  local_mocked_bindings(
    ._create_chat_handle = function(provider, model, host_url, system_prompt,
                                    seed, ellmer_params = NULL, ...) {
      seen[[length(seen) + 1]] <<- list(...)
      list()
    },
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L), metadata = ok_meta)
    },
    .package = "llmsim"
  )
  n_delay <- 0
  local_mocked_bindings(
    ._apply_delay = function(seconds) {
      n_delay <<- n_delay + 1
      if (n_delay == 2) stop("halt")
    },
    .package = "llmsim"
  )

  expect_error(suppressMessages(llmsim::llm_simulation(
    small_design(), iterations = 1, verbose = FALSE,
    response_schema = rating_schema,
    api_args = list(reasoning_effort = "low"), api_key = "sk-SECRET",
    checkpoint = checkpoint_options(dir = dir)
  )), "halt")
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  expect_equal(ckpt$call_args$chat_args, list(api_args = list(reasoning_effort = "low")))
  expect_false(grepl("SECRET", paste(deparse(ckpt), collapse = " ")))

  res <- llmsim::continue_simulation(dir, verbose = FALSE)
  expect_equal(nrow(res$data), 3)
  expect_equal(seen[[length(seen)]]$api_args, list(reasoning_effort = "low"))

  # A different option value is a different run
  expect_false(identical(
    llmsim:::._hash_call_args(res$metadata$call_args),
    llmsim:::._hash_call_args(modifyList(res$metadata$call_args,
                                         list(chat_args = list(api_args = list(reasoning_effort = "high")))))
  ))
})

test_that("a prompt read from a file resumes after trailing whitespace", {
  f <- withr::local_tempfile(fileext = ".md")
  writeLines(c("Rate {{item}}.", "", ""), f)
  design <- llmsim::create_design(prompt = f, items = "A", models = "m1",
                                  system_prompt = "")
  expect_identical(design$metadata$prompt, "Rate {{item}}.")
})

# --- call order -------------------------------------------------------------

test_that("random call orders are reproducible, keep results in grid order and resume", {
  design <- small_design(items = c("A", "B", "C", "D"), models = c("m1", "m2"))
  seeds <- 1001:1016
  run_log <- character()
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      run_log <<- c(run_log, prompt)
      list(parsed = list(rating = nchar(prompt)), metadata = ok_meta)
    },
    .package = "llmsim"
  )

  grid <- llmsim::llm_simulation(design, iterations = 2, seeds = seeds,
                                 response_schema = rating_schema, verbose = FALSE)
  run_log <- character()
  shuffled <- llmsim::llm_simulation(design, iterations = 2, seeds = seeds,
                                     call_order = "random",
                                     response_schema = rating_schema, verbose = FALSE)
  shuffled_log <- run_log

  # Same rows in the same (grid) order; only the run order differs
  cols <- c("model", "item_id", "iteration", "seed", "rating")
  expect_equal(shuffled$data[cols], grid$data[cols])
  expect_false(identical(shuffled$metadata$run_order, seq_len(16)))
  expect_setequal(shuffled$metadata$run_order, seq_len(16))

  # Same seeds -> same order; the user's RNG state is untouched
  withr::local_seed(1); before <- runif(1); set.seed(1)
  again <- llmsim:::._call_order(shuffled$metadata$condition_grid, seeds, "random")
  expect_equal(runif(1), before)
  expect_equal(again, shuffled$metadata$run_order)

  # Within-model shuffling keeps model blocks
  wm <- llmsim:::._call_order(shuffled$metadata$condition_grid, seeds,
                              "random_within_model")
  expect_equal(shuffled$metadata$condition_grid$model[wm], rep(c("m1", "m2"), each = 8))

  # Interrupt after 5 calls, then resume: identical final data
  dir <- withr::local_tempdir()
  n_delay <- 0
  local_mocked_bindings(
    ._apply_delay = function(seconds) {
      n_delay <<- n_delay + 1
      if (n_delay == 5) stop("halt")
    },
    .package = "llmsim"
  )
  expect_error(suppressMessages(llmsim::llm_simulation(
    design, iterations = 2, seeds = seeds, call_order = "random",
    response_schema = rating_schema, verbose = FALSE,
    checkpoint = checkpoint_options(dir = dir))), "halt")
  resumed <- llmsim::continue_simulation(dir, verbose = FALSE)
  expect_equal(resumed$data[cols], grid$data[cols])
})

test_that("verbose progress output works for grouped and shuffled orders", {
  local_mock_dispatch(list(rating = 1L))
  design <- small_design(models = c("m1", "m2"))
  expect_output(
    llmsim::llm_simulation(design, iterations = 2, response_schema = rating_schema),
    "Model 2/2: m2"
  )
  out <- capture.output(
    llmsim::llm_simulation(design, iterations = 2, call_order = "random",
                           response_schema = rating_schema)
  )
  expect_false(any(grepl("Model 1/2", out)))
  expect_true(any(grepl("All 12 calls (2 models, random order)", out, fixed = TRUE)))
})

test_that("print reports failed calls without a separate missing-responses line", {
  local_mock_dispatch(function(n) if (n == 1) NULL else list(rating = 2L))
  local_mocked_bindings(
    ._dispatch_llm = local({
      n <- 0
      function(chat_handle, prompt, response_schema) {
        n <<- n + 1
        if (n == 1) {
          list(parsed = NULL, metadata = modifyList(ok_meta, list(failure_reason = "HTTP 401 Unauthorized")))
        } else {
          list(parsed = list(rating = 2L), metadata = ok_meta)
        }
      }
    }),
    .package = "llmsim"
  )
  design <- llmsim::create_design(
    prompt = "Rate {{item}} {{tone}}.", items = c("A", "B"), models = "m1",
    system_prompt = "", factors = list(tone = c("a", "b"))
  )
  expect_warning(
    res <- llmsim::llm_simulation(design, iterations = 1, verbose = FALSE,
                                  response_schema = rating_schema),
    "HTTP 401 Unauthorized \\(1x\\)"
  )
  out <- paste(capture.output(print(res)), collapse = "\n")
  expect_match(out, "Total failed calls *: 1 of 4 \\(25.0%\\)")
  # Missing answers are the failed calls, so no extra line repeats them
  expect_no_match(out, "Missing responses")
  # No value_range was set, so no sub-line for rejected values
  expect_no_match(out, "outside value_range")
})

test_that("a model that cannot be used stops the run before a checkpoint is written", {
  dir <- withr::local_tempdir()
  fail <- TRUE
  local_mocked_bindings(
    ._create_chat_handle = function(...) if (fail) stop("no server") else list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L), metadata = ok_meta)
    },
    .package = "llmsim"
  )
  expect_error(suppressMessages(llmsim::llm_simulation(
    small_design(), iterations = 1, verbose = FALSE,
    response_schema = rating_schema,
    checkpoint = checkpoint_options(dir = dir))), "no server")
  # No call was made, so there is nothing to resume; the run starts again
  expect_false(file.exists(file.path(dir, "checkpoint.rds")))
  fail <- FALSE
  res <- suppressMessages(llmsim::llm_simulation(
    small_design(), iterations = 1, verbose = FALSE,
    response_schema = rating_schema,
    checkpoint = checkpoint_options(dir = dir)))
  expect_equal(nrow(res$data), 3)
})

# --- edge cases ---------------------------------------------------------------

test_that("a run in which every call fails can still be inspected and combined", {
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = NULL,
           metadata = modifyList(ok_meta, list(failure_reason = "HTTP 404 model not found")))
    },
    .package = "llmsim"
  )
  expect_warning(
    failed <- llmsim::llm_simulation(small_design(), iterations = 2, verbose = FALSE,
                                     response_schema = rating_schema),
    "6 of 6 LLM calls failed"
  )
  expect_type(failed$data$rating, "integer")
  expect_output(print(failed), "Total failed calls *: 6 of 6")
  expect_output(summary(failed), "Summary of simulation")
  agg <- suppressWarnings(llmsim::aggregate_simulation(failed, group_by = "model"))
  expect_true(is.na(agg$rating_agg))

  local_mock_dispatch(list(rating = 3L))
  ok <- llmsim::llm_simulation(small_design(), iterations = 2, verbose = FALSE,
                               response_schema = rating_schema)
  combined <- llmsim::combine_simulations(failed, ok)
  expect_equal(nrow(combined$data), 12)
  expect_type(combined$data$rating, "integer")
})

test_that("items with braces, quotes, non-ASCII and long text are sent verbatim", {
  items <- c("{{not a placeholder}}", "say \"hi\" and 'bye'", "Grüße, café, 日本語",
             paste(rep("long", 2000), collapse = " "), "back\\slash { } }}")
  prompts <- character()
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      prompts <<- c(prompts, prompt)
      list(parsed = list(rating = 1L), metadata = ok_meta)
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design(prompt = "Item: {{item}}", items = items,
                                  models = "m1", system_prompt = "")
  dir <- withr::local_tempdir()
  local_mocked_bindings(._apply_delay = function(seconds) stop("halt"), .package = "llmsim")
  expect_error(suppressMessages(llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE, response_schema = rating_schema,
    checkpoint = checkpoint_options(dir = dir))), "halt")
  local_mocked_bindings(._apply_delay = function(seconds) NULL, .package = "llmsim")
  res <- llmsim::continue_simulation(dir, verbose = FALSE)

  expect_equal(prompts, paste("Item:", items))
  expect_equal(res$metadata$call_args$items, items)

  path <- withr::local_tempfile(fileext = ".tar.gz")
  llmsim::archive_simulation(res, path)
  expect_equal(llmsim::read_simulation_archive(path)$metadata$call_args$items, items)
})

test_that("numeric factors keep their type and are written out in prompts", {
  prompts <- character()
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      prompts <<- c(prompts, prompt)
      list(parsed = list(rating = 1L), metadata = ok_meta)
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design(prompt = "Rate {{item}} for {{amount}}.",
                                  items = "A", models = "m1", system_prompt = "",
                                  factors = list(amount = c(100000, 250)))
  res <- llmsim::llm_simulation(design, iterations = 1, verbose = FALSE,
                                response_schema = rating_schema)
  expect_equal(prompts, c("Rate A for 100000.", "Rate A for 250."))
  expect_type(res$data$amount, "double")
})

test_that("the order of ... options does not change the checkpoint hash", {
  a <- llmsim:::._storable_chat_args(list(api_args = list(x = 1), echo = "none"))
  b <- llmsim:::._storable_chat_args(list(echo = "none", api_args = list(x = 1)))
  expect_identical(a, b)
})

test_that("chat creation is retried once the run has started", {
  n_create <- 0
  local_mocked_bindings(
    ._create_chat_handle = function(...) {
      n_create <<- n_create + 1
      # Creation 1 is the model check before the run; the setup of the
      # second call (creations 3 and 4) fails twice (server restarting)
      if (n_create %in% c(3, 4)) stop("Can't find locally running ollama.")
      list()
    },
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L), metadata = ok_meta)
    },
    .package = "llmsim"
  )
  res <- llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                                response_schema = rating_schema,
                                retry = retry_options(backoff_base = 0, backoff_max = 0))
  expect_equal(nrow(res$data), 3)
  expect_equal(n_create, 6)

  # An error in the model check stops the run before the first call
  n_create <- 0
  local_mocked_bindings(
    ._create_chat_handle = function(...) { n_create <<- n_create + 1; stop("model not installed") },
    .package = "llmsim"
  )
  expect_error(llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                                      response_schema = rating_schema),
               "model not installed")
  expect_equal(n_create, 1)
})

test_that("stripping items also clears raw responses that may repeat them", {
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = NULL,
           metadata = modifyList(ok_meta, list(failure_reason = "bad answer",
                                               failure_response = paste("I rate", prompt))))
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design(prompt = "{{item}}", items = "SECRET_STIMULUS",
                                  models = "m1", system_prompt = "")
  res <- suppressWarnings(llmsim::llm_simulation(design, iterations = 1, verbose = FALSE,
                                                 response_schema = rating_schema))
  expect_match(res$data$failure_response, "SECRET_STIMULUS")
  stripped <- llmsim::remove_items(res)
  expect_true(all(is.na(stripped$data$failure_response)))
  path <- withr::local_tempfile(fileext = ".tar.gz")
  suppressWarnings(llmsim::archive_simulation(stripped, path))
  exdir <- withr::local_tempdir()
  utils::untar(path, exdir = exdir)
  expect_false(grepl("SECRET_STIMULUS",
                     paste(deparse(readRDS(file.path(exdir, "sim_result.rds"))), collapse = "")))
})

test_that("combining keeps endpoints, run order and ellmer version per run", {
  local_mock_dispatch(list(rating = 1L))
  a <- llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                              response_schema = rating_schema)
  b <- llmsim::llm_simulation(small_design(), iterations = 2, verbose = FALSE,
                              response_schema = rating_schema, call_order = "random")
  combined <- llmsim::combine_simulations(a, b)
  expect_length(combined$metadata$endpoints, 2)
  expect_s3_class(combined$metadata$endpoints[[1]], "data.frame")
  expect_equal(lengths(combined$metadata$run_order), c(3, 6))
  expect_length(combined$metadata$ellmer_version, 2)
  # Chaining keeps one entry per run
  c3 <- llmsim::combine_simulations(combined, a)
  expect_length(c3$metadata$endpoints, 3)
  expect_equal(lengths(c3$metadata$run_order), c(3, 6, 3))
})

test_that("answers outside the declared values are flagged", {
  schema <- ellmer::type_object(
    label = ellmer::type_enum(c("pos", "neg")),
    flag  = ellmer::type_boolean(),
    n     = ellmer::type_integer()
  )
  row <- llmsim:::._extract_schema_fields(list(label = "maybe", flag = 2, n = TRUE), schema)
  expect_true(is.na(row$label))
  expect_true(is.na(row$flag))
  expect_true(is.na(row$n))
  probs <- attr(row, "problems")
  expect_length(probs, 3)
  expect_match(probs[1], "not one of the allowed values \\(pos, neg\\)")
  ok <- llmsim:::._extract_schema_fields(list(label = "pos", flag = 1, n = list(3)), schema)
  expect_equal(ok$label, "pos")
  expect_true(ok$flag)
  expect_identical(ok$n, 3L)
  expect_null(attr(ok, "problems"))
})

test_that("arguments that llmsim sets itself are rejected in ...", {
  expect_error(
    llmsim::llm_simulation(small_design(), 1, response_schema = rating_schema,
                           verbose = FALSE, base_url = "http://x"),
    "base_url cannot be passed"
  )
  expect_error(
    llmsim::llm_simulation(small_design(), 1, verbose = FALSE,
                           response_schema = ellmer::type_object()),
    "no fields"
  )
  expect_error(
    llmsim::llm_simulation(small_design(), 1, response_schema = rating_schema,
                           verbose = FALSE, ellmer_params = list(temperature = "hot")),
    "must be a number"
  )
})

test_that("credentials nested in ... options are not stored", {
  stored <- llmsim:::._storable_chat_args(list(
    api_args = list(reasoning_effort = "low", headers = list(Authorization = "Bearer x"))
  ))
  expect_equal(stored, list(api_args = list(reasoning_effort = "low")))
})

test_that("edited condition grids and mismatched checkpoints are rejected", {
  design <- small_design()
  design$design <- design$design[1:2, ]
  expect_error(
    llmsim::llm_simulation(design, 1, response_schema = rating_schema, verbose = FALSE),
    "does not match"
  )
  expect_identical(
    llmsim:::._hash_call_args(list(iterations = 10, seeds = 1:3)),
    llmsim:::._hash_call_args(list(iterations = 10L, seeds = c(1, 2, 3)))
  )
})

test_that("endpoint defaults handle trailing slashes and empty variables", {
  expect_equal(llmsim:::._resolve_endpoint("lmstudio", "m", "http://localhost:1234/v1/")$base_url,
               "http://localhost:1234")
  withr::local_envvar(OLLAMA_BASE_URL = "")
  expect_equal(llmsim:::._default_host_url("ollama"), "http://localhost:11434")
  expect_false(llmsim:::._is_retryable_error("parse error: premature EOF"))
})

test_that("summary shows a level for missing factor values", {
  local_mock_dispatch(list(rating = 1L))
  a <- llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                              response_schema = rating_schema)
  b <- llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                              response_schema = rating_schema,
                              ellmer_params = list(temperature = 0.5))
  out <- paste(capture.output(summary(llmsim::combine_simulations(a, b))), collapse = "\n")
  expect_match(out, "Factor: temperature \\(2 levels\\)")
  expect_match(out, "rating +NA ")
  expect_match(out, "rating +0.5 ")
})

test_that("the progress line is redrawn as a whole", {
  out <- capture.output(llmsim:::._draw_progress(5, 10, 25))
  expect_match(out, "^\\r  \\|=+ +\\|  50% ~25s left")
  # Each update starts at the beginning of the line, so no text accumulates
  out2 <- capture.output({
    llmsim:::._draw_progress(6, 10, 22)
    llmsim:::._draw_progress(6, 10, 21)
  })
  lines <- strsplit(paste(out2, collapse = ""), "\r", fixed = TRUE)[[1]]
  lines <- lines[nzchar(lines)]
  expect_length(lines, 2)
  expect_equal(lengths(regmatches(lines, gregexpr("left", lines))), c(1, 1))
})

test_that("the remaining time is rounded so that it does not jump", {
  fmt <- function(s) vapply(s, llmsim:::._format_duration, character(1))
  expect_equal(fmt(c(3, 9.9, 10, 23, 47, 57, 58, 61, 89, 754, 5399, 12600)),
               c("<10s", "<10s", "10s", "25s", "45s", "55s", "1m", "1m", "1m",
                 "13m", "90m", "3.5h"))
})

test_that("._with_local_seed draws the same in every RNG kind and restores the kind", {
  withr::local_rng_version("4.0.0")
  draw <- function() llmsim:::._with_local_seed(7, sample.int(100, 5))
  default <- draw()
  withr::with_preserve_seed({
    suppressWarnings(RNGkind("L'Ecuyer-CMRG", sample.kind = "Rounding"))
    expect_equal(draw(), default)
    expect_equal(RNGkind()[c(1, 3)], c("L'Ecuyer-CMRG", "Rounding"))
    RNGkind("default", "default", "default")
  })
})

test_that("a random-order run resumed under another RNG kind runs every call once", {
  dir <- withr::local_tempdir()
  n <- 0
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1
      if (n == 5) stop("server gone")
      list(parsed = list(rating = 1L), metadata = ok_meta)
    },
    .package = "llmsim"
  )
  design <- small_design(models = c("m1", "m2"))
  expect_error(suppressMessages(llmsim::llm_simulation(
    design, iterations = 2, seeds = 1:12, call_order = "random", verbose = FALSE,
    response_schema = rating_schema, checkpoint = checkpoint_options(dir = dir))),
    "server gone")
  withr::with_preserve_seed({
    suppressWarnings(RNGkind("L'Ecuyer-CMRG", sample.kind = "Rounding"))
    res <- llmsim::continue_simulation(dir, verbose = FALSE)
    RNGkind("default", "default", "default")
  })
  calls <- unique(res$data[, c("model", "item_id", "iteration")])
  expect_equal(nrow(res$data), 12)
  expect_equal(nrow(calls), 12)
  expect_equal(res$data$seed, res$metadata$seeds)
})

test_that("._check_saved_calls stops when the checkpoint holds other calls", {
  tasks <- data.frame(condition_id = c(1, 2, 3), iteration = c(1, 1, 1))
  saved <- tasks[c(2, 1), ]
  expect_null(llmsim:::._check_saved_calls(saved, tasks, c(2, 1, 3), "ck"))
  expect_error(llmsim:::._check_saved_calls(saved, tasks, c(1, 2, 3), "ck"),
               "not the first 2 calls of this run's call order \\(first difference at call 1\\)")
})

test_that("settings nested in api_args are stored; only credentials are dropped", {
  stored <- llmsim:::._storable_chat_args(list(
    api_key = "sk-1", api_headers = list(a = 1), echo = "none",
    api_args = list(max_completion_tokens = 50,
                    thinking = list(type = "enabled", budget_tokens = 1024),
                    Authorization = "Bearer x", extra = list(token = "t", keywords = "k"))
  ))
  expect_named(stored, c("api_args", "echo"))
  expect_equal(stored$api_args$max_completion_tokens, 50)
  expect_equal(stored$api_args$thinking$budget_tokens, 1024)
  expect_null(stored$api_args$Authorization)
  expect_null(stored$api_args$extra$token)
  expect_equal(stored$api_args$extra$keywords, "k")
})

test_that("continue_simulation() keeps nested api_args settings", {
  dir <- withr::local_tempdir()
  seen <- list()
  n <- 0
  local_mocked_bindings(
    ._create_chat_handle = function(provider, model, host_url, system_prompt, seed,
                                    ellmer_params = NULL, ...) {
      seen[[length(seen) + 1]] <<- list(...)$api_args
      list()
    },
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1
      if (n == 2) stop("server gone")
      list(parsed = list(rating = 1L), metadata = ok_meta)
    },
    .package = "llmsim"
  )
  expect_error(suppressMessages(llmsim::llm_simulation(
    small_design(), iterations = 1, verbose = FALSE, response_schema = rating_schema,
    checkpoint = checkpoint_options(dir = dir),
    api_args = list(max_completion_tokens = 50))), "server gone")
  llmsim::continue_simulation(dir, verbose = FALSE)
  expect_true(all(vapply(seen, function(a) identical(a$max_completion_tokens, 50), logical(1))))
})

test_that("the checkpoint hash of an existing run does not change", {
  # A changed hash would stop every existing checkpoint from resuming
  ca <- list(prompt = "Rate {{item}} {{style}}.", items = c("a", "b"),
             factors = list(style = c("formal", "casual")), models = "m1",
             provider = "ollama", host_url = "http://localhost:11434", system_prompt = "",
             iterations = 2L,
             response_schema = ellmer::type_object(rating = ellmer::type_integer("Rating")),
             seeds = 1:8, max_retries = 3L, backoff_base = 5, backoff_max = 60,
             ellmer_params = list(temperature = 1))
  expect_equal(llmsim:::._hash_call_args(ca), "8bab7f4418a3966d89a02b5ba004532f")
})

test_that("integer and double model settings give the same hash", {
  ca <- example_sim$metadata$call_args
  as_int <- modifyList(ca, list(ellmer_params = list(temperature = 1L, `gemma3:4b` = list(top_k = 40L))))
  as_dbl <- modifyList(ca, list(ellmer_params = list(temperature = 1, `gemma3:4b` = list(top_k = 40))))
  expect_equal(llmsim:::._hash_call_args(as_int), llmsim:::._hash_call_args(as_dbl))
})

test_that("a checkpoint of another run names the settings that differ", {
  ca <- example_sim$metadata$call_args
  changed <- modifyList(ca, list(iterations = 5, ellmer_params = list(temperature = 0.5)))
  expect_equal(llmsim:::._differing_settings(ca, changed), c("iterations", "ellmer_params"))
  expect_equal(llmsim:::._differing_settings(ca, ca), character(0))
  expect_equal(llmsim:::._differing_settings(NULL, ca), character(0))
})

test_that("the message after an interruption names every way to resume", {
  dir <- withr::local_tempdir()
  n <- 0
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1
      if (n == 2) stop("server gone")
      list(parsed = list(rating = 1L), metadata = ok_meta)
    },
    .package = "llmsim"
  )
  expect_message(
    expect_error(llmsim::llm_simulation(small_design(), iterations = 1, verbose = FALSE,
                                        response_schema = rating_schema,
                                        checkpoint = checkpoint_options(dir = dir)),
                 "server gone"),
    "run the same call again.*extend_simulation\\(\\) or replicate_simulation\\(\\).*continue_simulation")
})

test_that("LLMSIM_DISABLE_ENERGY accepts true, 1 and yes", {
  for (value in c("true", "1", "yes", "TRUE")) {
    withr::with_envvar(c(LLMSIM_DISABLE_ENERGY = value),
                       expect_false(llmsim:::._emissions_available()))
  }
})
