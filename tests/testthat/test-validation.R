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
      iterations = 1L,
      temperature = 1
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
      iterations = 1L,
      temperature = 0.7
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
      iterations = 1L,
      temperature = 1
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
      iterations = 1L,
      temperature = 1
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
      iterations = 1L,
      temperature = 1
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
      iterations = 1L,
      temperature = 1
    ),
    "conflict with reserved keys"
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
      iterations = 1L,
      temperature = 1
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
      iterations = 0L,
      temperature = 1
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
      iterations = 1.5,
      temperature = 1
    ),
    "type"
  )
})

test_that("rejects temperature outside [0, 2]", {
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
      temperature = 3
    ),
    "not <= 2"
  )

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
      temperature = -0.5
    ),
    "not >= 0"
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
      iterations = 1L,
      temperature = 1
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
      iterations = 1L,
      temperature = 1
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
      temperature = 1,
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
      temperature = 1,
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
      temperature = 1,
      response_schema = NULL,
      seeds = NULL
    )
  )
})
