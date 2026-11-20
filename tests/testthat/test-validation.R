test_that("accepts valid inputs silently", {
  tmpl <- "Rate {{item}} on {{scale}}."
  expect_silent(
    llmsim:::._validate_simulation_inputs(
      template = tmpl,
      items = c("A", "B"),
      factors = list(scale = c("0-100", "1-10")),
      models = c("llama3"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "You are helpful.",
      iterations = 1L
    )
  )
})

test_that("accepts empty factors list when only {{item}} placeholder used", {
  tmpl <- "Rate {{item}}."
  expect_silent(
    llmsim:::._validate_simulation_inputs(
      template = tmpl,
      items = c("X"),
      factors = list(),
      models = c("m1"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "Be helpful.",
      iterations = 1L
    )
  )
})

test_that("rejects empty template", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = character(0),
      items = c("A"),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L
    ),
    "length >= 1"
  )
})

test_that("rejects empty items", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = character(0),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L
    ),
    "length >= 1"
  )
})

test_that("rejects items with NA", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A", NA),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L
    ),
    "missing values"
  )
})

test_that("rejects factor names that clash with reserved keys", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(item = c("x")),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L
    ),
    "conflict with reserved"
  )
})

# ---- factor names must not collide with ANY built-in column ----

test_that("rejects factor names that clash with any built-in result column", {
  for (bad_name in c("item_id", "condition_id", "iteration", "seed",
                     "number_of_retries", "iteration_start_time", "duration_ms",
                     "tokens_in", "tokens_out", "cost_usd", "energy_kwh_share",
                     "failure_reason", "simulation_id")) {
    expect_error(
      llmsim:::._validate_simulation_inputs(
        template = "Rate {{item}}.",
        items = c("A"),
        factors = setNames(list(c("x", "y")), bad_name),
        models = c("m"),
        provider = "ollama",
        host_url = "http://localhost:11434",
        system_prompt = "p",
        iterations = 1L
      ),
      paste0(bad_name, " conflict with reserved")
    )
  }
})

test_that("error message lists the full reserved set", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(item_id = c("x", "y")),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L
    ),
    "Factor names cannot be: item, simulation_id, condition_id, item_text, filled_prompt, iteration, item_id, system_prompt, temperature, model, number_of_retries, iteration_start_time, duration_ms, tokens_in, tokens_out, cost_usd, energy_kwh_share, failure_reason, failure_response, seed"
  )
})

test_that("create_design rejects built-in-column factor names end-to-end", {
  # A factor named `item_id` would overwrite the integer item_id column
  # (all-NA item indices), so it must be rejected.
  expect_error(
    llmsim::create_design(
      prompt = "Rate {{item}}.",
      items = c("x"),
      factors = list(item_id = c("a", "b")),
      models = "m1",
      system_prompt = "p"
    ),
    "item_id conflict with reserved"
  )
  # A legitimate factor name still works.
  expect_s3_class(
    llmsim::create_design(
      prompt = "Rate {{item}} in {{style}}.",
      items = c("x"),
      factors = list(style = c("a", "b")),
      models = "m1",
      system_prompt = "p"
    ),
    "sim_design"
  )
})

test_that("rejects unknown placeholders in template", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}} on {{unknown}}.",
      items = c("A"),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L
    ),
    "not defined in factors"
  )
})

test_that("rejects iterations less than 1", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 0L
    ),
    "not >= 1"
  )
})

test_that("rejects non-integer n_iter", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1.5
    ),
    "type"
  )
})

test_that("rejects unnamed factors list", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(c("x")),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L
    ),
    "Must have names"
  )
})

test_that("rejects empty system_prompt", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = character(0),
      iterations = 1L
    ),
    "length >= 1"
  )
})

test_that("rejects non-numeric seeds", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L,
      seeds = c("a", "b")
    ),
    "Must be of type"
  )
})

test_that("rejects seeds with NA values", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L,
      seeds = c(1, NA)
    ),
    "missing values"
  )
})

test_that("accepts NULL seeds and response_schema", {
  expect_silent(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L,
      response_schema = NULL,
      seeds = NULL
    )
  )
})

# ---- temperature scalar / range validation ----

test_that("._check_temperature_range accepts an in-range scalar silently", {
  expect_silent(llmsim:::._check_temperature_range(list(temperature = 0.5), "ctx"))
  expect_silent(llmsim:::._check_temperature_range(list(temperature = 0), "ctx"))
  expect_silent(llmsim:::._check_temperature_range(list(temperature = 2), "ctx"))
  # No temperature at all: nothing to check.
  expect_silent(llmsim:::._check_temperature_range(list(other = 1), "ctx"))
  expect_silent(llmsim:::._check_temperature_range(NULL, "ctx"))
})

test_that("._check_temperature_range errors on a vector temperature", {
  # A vector would recycle into the result row and corrupt columns,
  # so it must be rejected outright (1.2).
  expect_error(
    llmsim:::._check_temperature_range(list(temperature = c(0.2, 0.7)), "ctx"),
    "must be a single numeric value"
  )
  # Non-numeric vectors are rejected too.
  expect_error(
    llmsim:::._check_temperature_range(list(temperature = c("low", "high")), "ctx"),
    "must be a single numeric value"
  )
})

test_that("._check_temperature_range warns on an out-of-range scalar", {
  expect_warning(
    llmsim:::._check_temperature_range(list(temperature = 3.5), "ctx"),
    "in \\[0, 2\\]"
  )
  expect_warning(
    llmsim:::._check_temperature_range(list(temperature = -0.1), "ctx"),
    "in \\[0, 2\\]"
  )
  # NA or text is not a temperature at all
  expect_error(
    llmsim:::._check_temperature_range(list(temperature = NA), "ctx"),
    "must be a number"
  )
})

test_that("._validate_ellmer_params checks temperature globally and per model", {
  # Global vector: error.
  expect_error(
    llmsim:::._validate_ellmer_params(list(temperature = c(0.1, 0.2)), "m1"),
    "must be a single numeric value"
  )
  # Per-model vector: error.
  expect_error(
    llmsim:::._validate_ellmer_params(list(m1 = list(temperature = c(0.1, 0.2))), "m1"),
    "must be a single numeric value"
  )
  # Global and per-model scalars: fine.
  expect_silent(
    llmsim:::._validate_ellmer_params(list(temperature = 0.5), "m1")
  )
  expect_silent(
    llmsim:::._validate_ellmer_params(list(m1 = list(temperature = 1.5)), "m1")
  )
  # NULL / no temperature: fine.
  expect_silent(llmsim:::._validate_ellmer_params(NULL, "m1"))
  expect_silent(llmsim:::._validate_ellmer_params(list(max_tokens = 100), "m1"))
})

test_that("._validate_simulation_inputs rejects vector temperature end-to-end", {
  expect_error(
    llmsim:::._validate_simulation_inputs(
      template = "Rate {{item}}.",
      items = c("A"),
      factors = list(),
      models = c("m"),
      provider = "ollama",
      host_url = "http://localhost:11434",
      system_prompt = "p",
      iterations = 1L,
      ellmer_params = list(temperature = c(0.1, 0.2))
    ),
    "must be a single numeric value"
  )
})

test_that("._validate_ellmer_params flags likely typos and rejects unknown models", {
  expect_warning(
    llmsim:::._validate_ellmer_params(list(tempreature = 0.2), "m1"),
    "Did you mean 'temperature'"
  )
  expect_error(
    llmsim:::._validate_ellmer_params(list(m2 = list(temperature = 0.2)), "m1"),
    "unknown model"
  )
  expect_error(
    llmsim:::._validate_ellmer_params(list(0.2), "m1"),
    "named list"
  )
  expect_message(
    llmsim:::._validate_ellmer_params(list(num_ctx = 4096), "m1"),
    "extra request field"
  )
})

test_that("._model_params merges global and per-model entries", {
  params <- list(temperature = 0.7, max_tokens = 100,
                 m1 = list(temperature = 0.2))
  expect_equal(llmsim:::._model_params(params, "m1"),
               list(temperature = 0.2, max_tokens = 100))
  expect_equal(llmsim:::._model_params(params, "m2"),
               list(temperature = 0.7, max_tokens = 100))
  expect_null(llmsim:::._model_params(list(m1 = list(top_p = 1)), "m2"))
  expect_null(llmsim:::._model_params(NULL, "m1"))
})
