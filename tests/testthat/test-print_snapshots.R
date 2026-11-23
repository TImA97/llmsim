# Snapshot tests for the console output of print/summary methods. Timing
# values vary between runs and are replaced before comparison.

scrub_times <- function(lines) {
  lines <- sub("(Durations? *: +).*", "\\1<time>", lines)
  lines <- sub("(Wall-clock time: ).*", "\\1<time>", lines)
  lines <- sub("(Run *: +).*", "\\1<time>", lines)
  lines <- sub("(  R *: +).*", "\\1<R version>", lines)
  sub("(Package *: +llmsim ).*", "\\1<version>", lines)
}

snapshot_result <- function() {
  n <- 0
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      n <<- n + 1
      if (n == 3) {
        return(list(parsed = NULL, metadata = list(
          duration_ms = NA, tokens_in = NA, tokens_out = NA, cost_usd = NA,
          failure_reason = "HTTP 503 Service Unavailable")))
      }
      list(parsed = list(rating = (n %% 5) + 1L),
           metadata = list(duration_ms = 100, tokens_in = 20L, tokens_out = 4L,
                           cost_usd = 0.001, failure_reason = NA))
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design(
    prompt = "Rate {{item}}. {{example}}",
    items = c("gift card", "jail cell", "starry sky"),
    models = c("model-a", "model-b"),
    system_prompt = "You are a rater.",
    factors = list(example = c(none = "", anchor = "Examples of a 9 are gun and thrill."))
  )
  suppressWarnings(llmsim::llm_simulation(
    design, iterations = 2, seeds = 1:24, verbose = FALSE,
    response_schema = ellmer::type_object(rating = ellmer::type_integer()),
    retry = retry_options(max_retries = 0)
  ))
}

test_that("print.sim_design output is stable", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}. {{example}}",
    items = c("gift card", "jail cell", "starry sky"),
    models = c("model-a", "model-b"),
    system_prompt = "You are a rater.",
    factors = list(example = c(none = "", anchor = "Examples of a 9 are gun and thrill."))
  )
  expect_snapshot(print(design))
})

test_that("print.sim_result output is stable", {
  res <- snapshot_result()
  expect_snapshot(print(res), transform = scrub_times)
})

test_that("summary.sim_result output is stable", {
  res <- snapshot_result()
  expect_snapshot(summary(res), transform = scrub_times)
})

test_that("print.cost_summary output is stable", {
  res <- snapshot_result()
  expect_snapshot(print(llmsim::cost_summary(res)), transform = scrub_times)
})

test_that("print of a combined result is stable", {
  res <- snapshot_result()
  combined <- llmsim::combine_simulations(res, snapshot_result())
  expect_snapshot(print(combined), transform = scrub_times)
})
