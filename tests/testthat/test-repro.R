# --- archive_simulation / read_simulation_archive / replicate_simulation ---

# Mocking infrastructure (mirrored from test-join_criterion.R)
response_schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating"),
  confidence = ellmer::type_integer("Confidence level")
)

run_with_mock <- function(mock_dispatch_fn, sim_call,
                          mock_chat_fn = default_mock_chat) {
  orig_dispatch <- llmsim:::._dispatch_llm
  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._dispatch_llm", mock_dispatch_fn, ns = "llmsim")
  assignInNamespace("._create_chat_handle", mock_chat_fn, ns = "llmsim")
  withr::defer(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"))
  withr::defer(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"))
  force(sim_call)
}

default_mock_chat <- function(provider, model, host_url, system_prompt, seed,
                              ellmer_params = NULL, ...) {
  function(messages) NULL
}

mock_dispatch_always_ok <- function(parsed_list, meta_list = NULL) {
  function(chat_handle, prompt, response_schema) {
    list(
      parsed = parsed_list,
      metadata = meta_list %||% list(
        duration_ms = 50,
        tokens_in = 20L,
        tokens_out = 8L,
        cost_usd = 0.0005,
        failure_reason = NA
      )
    )
  }
}

mock_sim_result <- function(dispatch_fn = mock_dispatch_always_ok(list(rating = 4L, confidence = 3L))) {
  design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.",
    items = c("A", "B"),
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater."
  )
  run_with_mock(dispatch_fn, {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      iterations = 1,
      response_schema = response_schema
    )
  })
}

# ---- ._describe_response_schema ----

test_that("._describe_response_schema returns field info for type_object", {
  schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating"),
    label  = ellmer::type_string("A text label")
  )
  desc <- llmsim:::._describe_response_schema(schema)

  expect_true("fields" %in% names(desc))
  expect_true("rating" %in% names(desc$fields))
  expect_true("label" %in% names(desc$fields))
  expect_equal(desc$fields$rating$type, "integer")
  expect_equal(desc$fields$rating$description, "Rating")
  expect_equal(desc$fields$label$type, "string")
  expect_equal(desc$fields$label$description, "A text label")
  expect_true("required" %in% names(desc))
  expect_true("additional_properties" %in% names(desc))
})

test_that("._describe_response_schema returns NULL for NULL input", {
  expect_null(llmsim:::._describe_response_schema(NULL))
})

test_that("._describe_response_schema output is JSON-serializable", {
  schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating")
  )
  desc <- llmsim:::._describe_response_schema(schema)
  # Should not error
  json_str <- jsonlite::toJSON(desc, auto_unbox = TRUE)
  expect_true(nchar(json_str) > 0)
})

test_that("._describe_response_schema keeps a stable hash for a normal schema", {
  # Fixed digest: the description (and with it the checkpoint hash of any
  # run using it) must not change when the description code is edited.
  # The values also depend on R's serialization, digest and ellmer's type
  # objects: if this test fails after updating one of these (with no change
  # to llmsim), checkpoints of older runs no longer match - check that
  # first before updating the values.
  schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating 1-7"),
    label  = ellmer::type_enum(c("pos", "neg"), "Sentiment")
  )
  desc <- llmsim:::._describe_response_schema(schema)
  expect_equal(digest::digest(desc), "629c21f8b75ed3d5b53ab71cb015c4af")
  expect_equal(llmsim:::._hash_call_args(list(iterations = 1L,
                                              response_schema = schema)),
               "6102c5014dcf3411c6e6082aeb657f01")
})

test_that("._describe_response_schema survives missing deprecated properties", {
  # S7 objects whose @required / @additional_properties slots are gone
  # (the properties behind these are deprecated in ellmer's type_object()).
  # Such a schema must still describe, with ellmer's current defaults as
  # fallback, and the nested type's @required must fall back the same way.
  setClass("llmsim_stub_schema", slots = c(properties = "list"),
           where = environment())
  setClass("llmsim_stub_type", slots = c(description = "character"),
           where = environment())
  stub <- new("llmsim_stub_schema",
              properties = list(field_a = new("llmsim_stub_type",
                                              description = "d")))
  desc <- llmsim:::._describe_response_schema(stub)
  expect_identical(desc$required, TRUE)
  expect_identical(desc$additional_properties, FALSE)
  expect_identical(desc$fields$field_a$required, TRUE)
})

# ---- archive_simulation ----

test_that("archive_simulation creates a tarball with expected files", {
  res <- mock_sim_result()
  tar_path <- file.path(tempfile("sim_archive_"), "test.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))

  result_path <- llmsim::archive_simulation(res, tar_path)
  expect_equal(result_path, tar_path)
  expect_true(file.exists(tar_path))

  # Extract and check contents
  extract_dir <- tempfile("repro_extract_")
  dir.create(extract_dir, recursive = TRUE)
  on.exit(unlink(extract_dir, recursive = TRUE), add = TRUE)
  utils::untar(tar_path, exdir = extract_dir)

  expect_true(file.exists(file.path(extract_dir, "sim_result.rds")))
  expect_true(file.exists(file.path(extract_dir, "config.json")))
  expect_true(file.exists(file.path(extract_dir, "seeds.rds")))
  expect_true(file.exists(file.path(extract_dir, "session_info.txt")))
  expect_true(file.exists(file.path(extract_dir, "prompt_template.txt")))
  expect_true(file.exists(file.path(extract_dir, "response_schema.rds")))
})

test_that("archive_simulation config.json contains response_schema description", {
  res <- mock_sim_result()
  tar_path <- file.path(tempfile("sim_archive_"), "test.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))

  llmsim::archive_simulation(res, tar_path)

  extract_dir <- tempfile("repro_extract_")
  dir.create(extract_dir, recursive = TRUE)
  on.exit(unlink(extract_dir, recursive = TRUE), add = TRUE)
  utils::untar(tar_path, exdir = extract_dir)

  config <- jsonlite::read_json(file.path(extract_dir, "config.json"))
  expect_true("response_schema" %in% names(config))
  expect_true(!is.null(config$response_schema))
  expect_true("fields" %in% names(config$response_schema))
  expect_true("rating" %in% names(config$response_schema$fields))
  expect_true("confidence" %in% names(config$response_schema$fields))
})

test_that("archive_simulation stores correct call args in config.json", {
  res <- mock_sim_result()
  tar_path <- file.path(tempfile("sim_archive_"), "test.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))

  llmsim::archive_simulation(res, tar_path)

  extract_dir <- tempfile("repro_extract_")
  dir.create(extract_dir, recursive = TRUE)
  on.exit(unlink(extract_dir, recursive = TRUE), add = TRUE)
  utils::untar(tar_path, exdir = extract_dir)

  config <- jsonlite::read_json(file.path(extract_dir, "config.json"))
  expect_equal(config$models, "llama3")
  expect_equal(config$provider, "ollama")
  expect_equal(config$host_url, "http://localhost:11434")
  expect_equal(config$iterations, 1)
})

test_that("archive_simulation saves response_schema.rds that round-trips", {
  res <- mock_sim_result()
  tar_path <- file.path(tempfile("sim_archive_"), "test.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))

  llmsim::archive_simulation(res, tar_path)

  extract_dir <- tempfile("repro_extract_")
  dir.create(extract_dir, recursive = TRUE)
  on.exit(unlink(extract_dir, recursive = TRUE), add = TRUE)
  utils::untar(tar_path, exdir = extract_dir)

  loaded_schema <- readRDS(file.path(extract_dir, "response_schema.rds"))
  original_schema <- res$metadata$call_args$response_schema
  # S7 objects may differ in internal attrs after RDS round-trip; compare structure
  expect_equal(names(loaded_schema@properties), names(original_schema@properties))
  for (nm in names(original_schema@properties)) {
    expect_equal(loaded_schema@properties[[nm]]@type,
                 original_schema@properties[[nm]]@type)
  }
})

test_that("archive_simulation errors on non-tar.gz path", {
  res <- mock_sim_result()
  expect_error(
    llmsim::archive_simulation(res, "/tmp/not_a_tarball.zip"),
    "tar\\.gz"
  )
})

test_that("archive_simulation errors on non-sim_result input", {
  tar_path <- file.path(tempfile("sim_archive_"), "test.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))
  expect_error(
    llmsim::archive_simulation(data.frame(x = 1), tar_path)
  )
})

# ---- read_simulation_archive ----

test_that("read_simulation_archive loads a sim_result from tarball", {
  res <- mock_sim_result()
  tar_path <- file.path(tempfile("sim_archive_"), "test.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))

  llmsim::archive_simulation(res, tar_path)
  loaded <- llmsim::read_simulation_archive(tar_path)

  expect_s3_class(loaded, "sim_result")
  expect_equal(nrow(loaded$data), nrow(res$data))
  expect_equal(loaded$metadata$call_args, res$metadata$call_args)
})

test_that("read_simulation_archive preserves metadata elements", {
  res <- mock_sim_result()
  tar_path <- file.path(tempfile("sim_archive_"), "test.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))

  llmsim::archive_simulation(res, tar_path)
  loaded <- llmsim::read_simulation_archive(tar_path)

  expect_equal(loaded$metadata$seeds, res$metadata$seeds)
  expect_equal(loaded$metadata$start_time, res$metadata$start_time)
  expect_equal(loaded$metadata$end_time, res$metadata$end_time)
})

test_that("read_simulation_archive errors on non-existent file", {
  expect_error(
    llmsim::read_simulation_archive("/nonexistent/path/test.tar.gz")
  )
})

test_that("read_simulation_archive errors on non-tar.gz path", {
  tmp <- tempfile("test_")
  writeLines("dummy", con = tmp)
  on.exit(unlink(tmp))
  expect_error(
    llmsim::read_simulation_archive(tmp),
    "tar\\.gz"
  )
})

# ---- warn_version_mismatch ----

test_that("warn_version_mismatch warns on version difference", {
  res <- mock_sim_result()
  res$metadata$package_version <- "0.0.0.1"
  expect_warning(llmsim:::._warn_version_mismatch(res))
})

test_that("warn_version_mismatch does not warn on matching version", {
  res <- mock_sim_result()
  # metadata already has the current package version from mock_sim_result
  expect_silent(llmsim:::._warn_version_mismatch(res))
})

test_that("warn_version_mismatch warns on an ellmer version difference", {
  res <- mock_sim_result()
  res$metadata$ellmer_version <- "0.0.0.1"
  expect_warning(llmsim:::._warn_version_mismatch(res), "ellmer 0\\.0\\.0\\.1")
})

test_that("warn_version_mismatch warns when a result mixes ellmer versions", {
  # A run resumed across an ellmer update records both versions; the
  # comparison must not break on the length-2 vector.
  res <- mock_sim_result()
  res$metadata$ellmer_version <- c("0.0.0.1",
                                   as.character(utils::packageVersion("ellmer")))
  expect_warning(llmsim:::._warn_version_mismatch(res), "ellmer 0\\.0\\.0\\.1")
})

test_that("warn_version_mismatch warns when one combined ellmer version differs", {
  res <- mock_sim_result()
  res2 <- mock_sim_result()
  res2$metadata$ellmer_version <- "0.0.0.1"
  combined <- llmsim::combine_simulations(res, res2)

  expect_warning(llmsim:::._warn_version_mismatch(combined))
})

# ---- replicate_simulation ----

test_that("replicate_simulation re-runs with new iterations", {
  res <- mock_sim_result()
  original_iterations <- res$metadata$call_args$iterations

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L, confidence = 2L)), {
    reprod <- llmsim::replicate_simulation(res, iterations = 2, verbose = FALSE)
  })

  expect_s3_class(reprod, "sim_result")
  # New run should have more rows (iterations = 2 vs original iterations = 1)
  expect_true(nrow(reprod$data) > nrow(res$data))
  # Should use original design parameters
  expect_equal(reprod$metadata$call_args$prompt, res$metadata$call_args$prompt)
  expect_equal(reprod$metadata$call_args$items, res$metadata$call_args$items)
  expect_equal(reprod$metadata$call_args$models, res$metadata$call_args$models)
})

test_that("replicate_simulation errors on invalid iterations", {
  res <- mock_sim_result()
  expect_error(llmsim::replicate_simulation(res, iterations = 0))
  expect_error(llmsim::replicate_simulation(res, iterations = -1))
})

test_that("replicate_simulation errors on non-sim_result input", {
  expect_error(
    llmsim::replicate_simulation(data.frame(x = 1), iterations = 2)
  )
})

test_that("replicate_simulation errors on combined sim_result", {
  res <- mock_sim_result()
  res2 <- mock_sim_result()
  combined <- llmsim::combine_simulations(res, res2)
  expect_error(
    llmsim::replicate_simulation(combined, iterations = 2),
    "combined"
  )
})

## archive_simulation with combined results

test_that("archive_simulation works on combined sim_result", {
  res <- mock_sim_result()
  res2 <- mock_sim_result()
  combined <- llmsim::combine_simulations(res, res2)

  tar_path <- file.path(tempfile("sim_archive_"), "combined.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))

  result_path <- llmsim::archive_simulation(combined, tar_path)
  expect_equal(result_path, tar_path)
  expect_true(file.exists(tar_path))

  extract_dir <- tempfile("repro_extract_")
  dir.create(extract_dir, recursive = TRUE)
  on.exit(unlink(extract_dir, recursive = TRUE), add = TRUE)
  utils::untar(tar_path, exdir = extract_dir)

  expect_true(file.exists(file.path(extract_dir, "sim_result.rds")))
  expect_true(file.exists(file.path(extract_dir, "config.json")))
  expect_true(file.exists(file.path(extract_dir, "session_info.txt")))

  config <- jsonlite::read_json(file.path(extract_dir, "config.json"))
  expect_true(config$combined)
  expect_equal(config$n_sims, 2)
})

## warn_version_mismatch with combined results

test_that("warn_version_mismatch handles combined result package_version list", {
  res <- mock_sim_result()
  res2 <- mock_sim_result()
  combined <- llmsim::combine_simulations(res, res2)

  # combined package_version is a list of two current versions — should not warn
  expect_silent(llmsim:::._warn_version_mismatch(combined))
})

test_that("warn_version_mismatch warns when one combined version differs", {
  res <- mock_sim_result()
  res2 <- mock_sim_result()
  res2$metadata$package_version <- "0.0.0.1"
  combined <- llmsim::combine_simulations(res, res2)

  expect_warning(llmsim:::._warn_version_mismatch(combined))
})

test_that("replicate_simulation(seeds = 'same') reuses the original seeds", {
  res <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L, confidence = 2L)), {
    same <- llmsim::replicate_simulation(res, seeds = "same", verbose = FALSE)
    fresh <- llmsim::replicate_simulation(res, verbose = FALSE)
  })

  expect_equal(same$metadata$seeds, res$metadata$seeds)
  expect_equal(nrow(same$data), nrow(res$data))
  expect_false(identical(fresh$metadata$seeds, res$metadata$seeds))
  expect_error(
    llmsim::replicate_simulation(res, iterations = 3, seeds = "same"),
    "original number of iterations"
  )
})

test_that("config.json keeps names, settings and provenance", {
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = NA, failure_reason = NA))
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design(
    prompt = "Rate {{item}}. {{ex}}", items = c("A", "B"),
    models = c("m1", "m2"), system_prompt = "",
    factors = list(ex = c(none = "", anchor = "An anchor example."))
  )
  res <- llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE, call_order = "random",
    host_url = c(m1 = "http://a:11434", m2 = "http://b:11434"),
    response_schema = ellmer::type_object(rating = ellmer::type_integer())
  )
  read_config <- function(r) {
    path <- withr::local_tempfile(fileext = ".tar.gz", .local_envir = parent.frame())
    llmsim::archive_simulation(r, path)
    exdir <- withr::local_tempdir(.local_envir = parent.frame())
    utils::untar(path, exdir = exdir)
    jsonlite::read_json(file.path(exdir, "config.json"))
  }
  cfg <- read_config(res)
  expect_equal(cfg$host_url, list(m1 = "http://a:11434", m2 = "http://b:11434"))
  expect_equal(names(cfg$factors$ex), c("none", "anchor"))
  expect_equal(cfg$call_order, "random")
  expect_match(cfg$seeds, "seeds.rds")
  expect_true(all(c("max_retries", "ellmer_version", "package_version", "endpoints") %in% names(cfg)))

  combined <- llmsim::combine_simulations(res, res)
  cfg2 <- read_config(combined)
  expect_length(cfg2$runs, 2)
  expect_equal(cfg2$runs[[2]]$host_url$m2, "http://b:11434")
})
