# --- Analysis functions: theme_sim, missingness_report, plot_distribution ---

response_schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating"),
  confidence = ellmer::type_integer("Confidence level")
)

# --- Helper: run llm_simulation with mocked dispatch ---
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
                              temperature, ...) {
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

# Mock dispatch that alternates success/failure (every other call fails)
mock_dispatch_mixed <- function() {
  call_counter <- 0
  function(chat_handle, prompt, response_schema) {
    call_counter <<- call_counter + 1
    if (call_counter %% 2 == 0) {
      list(
        parsed = list(rating = 5L, confidence = 4L),
        metadata = list(
          duration_ms = 60, tokens_in = 22L, tokens_out = 6L,
          cost_usd = 0.0003, failure_reason = NA
        )
      )
    } else {
      list(
        parsed = NULL,
        metadata = list(
          duration_ms = NA, tokens_in = NA, tokens_out = NA,
          cost_usd = NA, failure_reason = "simulated error"
        )
      )
    }
  }
}

# Build a sim_result for testing
mock_sim_result <- function(dispatch_fn = mock_dispatch_always_ok(list(rating = 4L, confidence = 3L))) {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}",
    items = c("A", "B"),
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  run_with_mock(dispatch_fn, {
    llmsim::llm_simulation(
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      n_iter = 1,
      response_schema = response_schema
    )
  })
}

# --- theme_sim ---

test_that("theme_sim returns a ggplot2 theme", {
  th <- llmsim::theme_sim()
  expect_true(inherits(th, "theme"))
})

test_that("theme_sim can be added to a ggplot object", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    llmsim::theme_sim()
  expect_true(inherits(p, "gg"))
})

# --- missingness_report ---

test_that("missingness_report returns a data frame with expected columns", {
  res <- mock_sim_result()
  rpt <- llmsim::missingness_report(res)
  expect_s3_class(rpt, "data.frame")
  expect_true(all(c("model", "n", "n_na", "na_rate", "flagged") %in% names(rpt)))
})

test_that("missingness_report flags high NA rates", {
  res <- mock_sim_result(mock_dispatch_mixed())
  rpt <- llmsim::missingness_report(res, threshold = 0.01)
  expect_true(any(rpt$flagged))
})

test_that("missingness_report with all-success has no flags", {
  res <- mock_sim_result()
  rpt <- llmsim::missingness_report(res)
  expect_false(any(rpt$flagged))
})

test_that("missingness_report respects custom groups", {
  res <- mock_sim_result()
  rpt <- llmsim::missingness_report(res, groups = c("model", "style"))
  expect_true("style" %in% names(rpt))
})

test_that("missingness_report errors on bad groups", {
  res <- mock_sim_result()
  expect_error(llmsim::missingness_report(res, groups = "nonexistent_col"))
})

test_that("missingness_report errors on non-sim_result input", {
  expect_error(llmsim::missingness_report(data.frame(x = 1)))
})

# --- plot_distribution ---

test_that("plot_distribution returns a ggplot object", {
  res <- mock_sim_result()
  p <- llmsim::plot_distribution(res)
  expect_true(inherits(p, "gg"))
})

test_that("plot_distribution with facet_by returns faceted plot", {
  res <- mock_sim_result()
  p <- llmsim::plot_distribution(res, facet_by = "model")
  expect_true(inherits(p, "gg"))
})

test_that("plot_distribution with geom=density works", {
  res <- mock_sim_result()
  p <- llmsim::plot_distribution(res, geom = "density")
  expect_true(inherits(p, "gg"))
})

test_that("plot_distribution errors on bad value_col", {
  res <- mock_sim_result()
  expect_error(llmsim::plot_distribution(res, value_col = "nonexistent"))
})

test_that("plot_distribution errors on bad facet_by", {
  res <- mock_sim_result()
  expect_error(llmsim::plot_distribution(res, facet_by = "nonexistent"))
})

test_that("plot_distribution errors on non-sim_result input", {
  expect_error(llmsim::plot_distribution(data.frame(x = 1)))
})
