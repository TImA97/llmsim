# Tests for the shared re-run helpers ._design_from_call_args() / ._rerun_args()

# Complete stored call arguments as a current llm_simulation() would store them
base_call_args <- function() {
  list(
    prompt          = "Rate {{item}}",
    items           = "A",
    factors         = list(),
    models          = "m1",
    provider        = "ollama",
    host_url        = "http://localhost:11434",
    system_prompt   = "You are a rater.",
    iterations      = 1L,
    response_schema = ellmer::type_object(rating = ellmer::type_integer()),
    value_range     = NULL,
    seeds           = NULL,
    max_text_length = 20,
    max_retries     = 3,
    backoff_base    = 5,
    backoff_max     = 60,
    ellmer_params   = list(temperature = 0.3),
    delay           = 0,
    track_energy    = "off",
    strip_items     = FALSE,
    call_order      = "random"
  )
}

# A sim_result whose metadata stores the given call arguments
fake_result <- function(call_args, combined = FALSE) {
  data <- data.frame(model = "m1", item_id = 1L, iteration = 1L, rating = 5L)
  if (combined) {
    data$simulation_id <- factor("simulation_1")
    metadata <- list(call_args = list(call_args, call_args))
  } else {
    metadata <- list(call_args = call_args)
  }
  structure(list(data = data, metadata = metadata), class = "sim_result")
}

# Capture the argument list that the expression passes to llm_simulation()
capture_rerun_args <- function(expr) {
  env <- new.env(parent = emptyenv())
  orig_llm     <- llmsim:::llm_simulation
  orig_combine <- llmsim:::combine_simulations
  orig_warn    <- llmsim:::._warn_endpoint_changes
  mock_llm <- function(...) {
    given <- names(as.list(sys.call()))[-1L]
    args <- as.list(environment())
    env$captured <- modifyList(args[intersect(given, names(args))], list(...))
    structure(list(data = data.frame(iteration = 1L),
                   metadata = list(endpoints = NULL)), class = "sim_result")
  }
  formals(mock_llm) <- formals(orig_llm)
  assignInNamespace("llm_simulation", mock_llm, ns = "llmsim")
  assignInNamespace("combine_simulations", function(...) NULL, ns = "llmsim")
  assignInNamespace("._warn_endpoint_changes", function(...) NULL, ns = "llmsim")
  withr::defer({
    assignInNamespace("llm_simulation", orig_llm, ns = "llmsim")
    assignInNamespace("combine_simulations", orig_combine, ns = "llmsim")
    assignInNamespace("._warn_endpoint_changes", orig_warn, ns = "llmsim")
  })
  suppressWarnings(suppressMessages(force(expr)))
  env$captured
}

# ------------------------------------------------------------------
# ._design_from_call_args()
# ------------------------------------------------------------------

test_that("._design_from_call_args rebuilds the design", {
  ca <- base_call_args()
  design <- llmsim:::._design_from_call_args(ca)
  manual <- llmsim::create_design(prompt = ca$prompt, items = ca$items,
                                  models = ca$models,
                                  system_prompt = ca$system_prompt,
                                  factors = ca$factors)
  expect_identical(design$metadata$prompt, manual$metadata$prompt)
  expect_identical(design$metadata$items, manual$metadata$items)
  expect_identical(design$metadata$models, manual$metadata$models)
})

test_that("._design_from_call_args takes an items override", {
  ca <- base_call_args()
  ca$items <- NULL
  design <- llmsim:::._design_from_call_args(ca, items = c("A", "B"))
  expect_identical(design$metadata$items, c("A", "B"))
})

# ------------------------------------------------------------------
# ._rerun_args()
# ------------------------------------------------------------------

test_that("._rerun_args copies the shared settings from call_args", {
  ca <- base_call_args()
  design <- llmsim::create_design(prompt = ca$prompt, items = ca$items,
                                  models = ca$models,
                                  system_prompt = ca$system_prompt,
                                  factors = ca$factors)
  args <- llmsim:::._rerun_args(ca, design)
  expect_identical(args$provider, "ollama")
  expect_identical(args$host_url, "http://localhost:11434")
  expect_identical(args$value_range, NULL)
  expect_identical(args$max_text_length, 20)
  expect_identical(args$ellmer_params, list(temperature = 0.3))
  expect_identical(args$delay, 0)
  expect_identical(args$track_energy, "off")
  expect_identical(args$call_order, "random")
  retry <- args$retry
  expect_identical(retry$max_retries, 3L)
  expect_identical(retry$backoff_base, 5)
  expect_identical(retry$backoff_max, 60)
  expect_true("design" %in% names(args))
})

test_that("._rerun_args uses today's defaults for old results", {
  ca <- base_call_args()
  # A result made before these arguments existed
  ca[c("track_energy", "call_order", "value_range", "strip_items")] <- NULL
  design <- llmsim:::._design_from_call_args(ca)
  args <- llmsim:::._rerun_args(ca, design)
  expect_identical(args$track_energy, "auto")
  expect_identical(args$call_order, "grid")
  expect_identical(args$value_range, NULL)
})

# ------------------------------------------------------------------
# No argument of llm_simulation() may be forgotten when re-running
# ------------------------------------------------------------------

test_that("every argument of llm_simulation() is covered when re-running", {
  all_args <- setdiff(names(formals(llmsim::llm_simulation)), "...")
  ca <- base_call_args()
  design <- llmsim:::._design_from_call_args(ca)
  shared <- names(llmsim:::._rerun_args(ca, design))

  # Checkpoint for continue_simulation(): only call_args must be present
  ckpt_dir <- tempfile("rerun_ckpt")
  dir.create(ckpt_dir)
  withr::defer(unlink(ckpt_dir, recursive = TRUE))
  saveRDS(list(call_args = ca), file.path(ckpt_dir, "checkpoint.rds"))

  captured <- list(
    continue_simulation  = capture_rerun_args(
      llmsim::continue_simulation(ckpt_dir)),
    extend_simulation    = capture_rerun_args(
      llmsim::extend_simulation(fake_result(ca))),
    replicate_simulation = capture_rerun_args(
      llmsim::replicate_simulation(fake_result(ca)))
  )

  # Arguments deliberately left to llm_simulation()'s defaults
  not_passed <- list(
    continue_simulation  = character(0),
    extend_simulation    = "show_errors",
    replicate_simulation = c("checkpoint", "show_errors")
  )

  for (fn in names(captured)) {
    expect_false(is.null(captured[[fn]]), info = fn)
    covered <- union(shared, names(captured[[fn]]))
    expect_setequal(setdiff(all_args, covered), not_passed[[fn]])
  }
})

test_that("re-run functions keep the stored settings in the arguments", {
  ca <- base_call_args()
  args <- capture_rerun_args(llmsim::extend_simulation(fake_result(ca)))
  expect_identical(args$track_energy, "off")
  expect_identical(args$call_order, "random")
  expect_identical(args$ellmer_params, list(temperature = 0.3))
  # extend starts a new run: fresh seeds
  expect_true("seeds" %in% names(args))
  expect_null(args$seeds)

  args <- capture_rerun_args(llmsim::replicate_simulation(fake_result(ca)))
  expect_identical(args$track_energy, "off")
  expect_identical(args$call_order, "random")
  # seeds = "new" (default): llm_simulation() generates them
  expect_null(args$seeds)
})
