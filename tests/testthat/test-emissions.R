# Tests for energy consumption tracking (codecarbon via reticulate).
# codecarbon is mocked so tests do not require reticulate/Python.

response_schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating")
)

# --- mock chat handle + dispatch (mirrors test-simulation_integration.R) ---

default_mock_chat <- function(provider, model, host_url, system_prompt, seed,
                              ellmer_params = NULL, ...) {
  function(messages) NULL
}

mock_dispatch_always_ok <- function(parsed_list, meta_list = NULL) {
  function(chat_handle, prompt, response_schema) {
    meta <- if (is.null(meta_list)) {
      list(duration_ms = 50, tokens_in = 20L, tokens_out = 8L,
           cost_usd = 0.0005, failure_reason = NA)
    } else {
      meta_list
    }
    list(parsed = parsed_list, metadata = meta)
  }
}

# --- fake codecarbon tracker (a plain list exposing the R-side API) ---

make_fake_tracker <- function(per_call_kwh = 0.0021) {
  tr <- list()
  tr$start      <- function() invisible(tr)
  tr$stop       <- function() list(energy_consumed = per_call_kwh * 2)
  tr$start_task <- function(name) invisible(NULL)
  tr$stop_task  <- function(name) list(energy_consumed = per_call_kwh)
  tr
}

# --- combined mock runner: dispatch + optional emissions ---

run_sim <- function(mock_dispatch_fn, sim_call,
                    mock_chat_fn = default_mock_chat,
                    emissions_available = NULL,
                    fake_tracker = NULL) {
  orig_dispatch <- llmsim:::._dispatch_llm
  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._dispatch_llm", mock_dispatch_fn, ns = "llmsim")
  assignInNamespace("._create_chat_handle", mock_chat_fn, ns = "llmsim")
  withr::defer(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"))
  withr::defer(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"))

  if (!is.null(emissions_available)) {
    orig_avail <- llmsim:::._emissions_available
    assignInNamespace("._emissions_available", function() emissions_available,
                      ns = "llmsim")
    withr::defer(assignInNamespace("._emissions_available", orig_avail, ns = "llmsim"))
  }
  if (!is.null(fake_tracker)) {
    orig_create <- llmsim:::._create_emissions_tracker
    assignInNamespace("._create_emissions_tracker", function() fake_tracker,
                      ns = "llmsim")
    withr::defer(assignInNamespace("._create_emissions_tracker", orig_create,
                                   ns = "llmsim"))
  }

  force(sim_call)
}

make_design <- function() {
  llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("x", "y"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )
}

# --- heuristic unit tests ---

test_that("._is_local_host classifies URLs", {
  expect_true(llmsim:::._is_local_host("http://localhost:11434"))
  expect_true(llmsim:::._is_local_host("http://127.0.0.1:8080/v1"))
  expect_true(llmsim:::._is_local_host("http://10.0.0.5:8000"))
  expect_true(llmsim:::._is_local_host("http://192.168.1.10:8000"))
  expect_true(llmsim:::._is_local_host("http://172.16.5.4:8000"))
  expect_false(llmsim:::._is_local_host("https://api.openai.com/v1"))
  expect_false(llmsim:::._is_local_host("https://api.anthropic.com"))
  # No host supplied -> locality cannot be confirmed, so FALSE
  expect_false(llmsim:::._is_local_host(NULL))
})

test_that("._is_local_inference classifies providers", {
  expect_true(llmsim:::._is_local_inference("ollama", NULL))
  expect_true(llmsim:::._is_local_inference("lmstudio", "http://localhost:1234"))
  expect_true(llmsim:::._is_local_inference("openai_compatible", "http://10.0.0.1:8000"))
  # openai_compatible is decided by host_url: remote / unknown -> not local
  expect_false(llmsim:::._is_local_inference("openai_compatible", "https://api.openai.com/v1"))
  expect_false(llmsim:::._is_local_inference("openai_compatible", NULL))
  expect_false(llmsim:::._is_local_inference("openai", NULL))
  expect_false(llmsim:::._is_local_inference("anthropic", NULL))
  expect_false(llmsim:::._is_local_inference("groq", NULL))
  expect_false(llmsim:::._is_local_inference("openrouter", NULL))
})

test_that("._extract_energy_kwh extracts numeric energy", {
  expect_equal(llmsim:::._extract_energy_kwh(list(energy_consumed = 0.005)), 0.005)
  expect_true(is.na(llmsim:::._extract_energy_kwh(NULL)))
  expect_true(is.na(llmsim:::._extract_energy_kwh(list(energy_consumed = NA))))
  expect_true(is.na(llmsim:::._extract_energy_kwh(list())))
})

test_that("._emissions_tracker_class resolves the tracker class across codecarbon versions", {
  # Modern codecarbon (>= 1.x): only EmissionsTracker present
  expect_identical(llmsim:::._emissions_tracker_class(list(EmissionsTracker = "ET")), "ET")
  # Legacy codecarbon: only CarbonTracker present
  expect_identical(llmsim:::._emissions_tracker_class(list(CarbonTracker = "CT")), "CT")
  # Both present: prefer the modern name
  expect_identical(
    llmsim:::._emissions_tracker_class(list(EmissionsTracker = "ET", CarbonTracker = "CT")),
    "ET"
  )
  # Neither present
  expect_null(llmsim:::._emissions_tracker_class(list()))
})

test_that("._emissions_tracker_class survives a missing attribute throwing", {
  # A real Python module *raises* (not NULL) when an attribute is absent.
  # Simulate that so we prove the fallback path does not error out.
  make_faking_module <- function(present_name, present_val) {
    cl <- paste0("fake_cc_", make.unique(present_name))
    method <- function(x, name) {
      if (identical(name, present_name)) return(present_val)
      stop("AttributeError: module has no attribute '", name, "'", call. = FALSE)
    }
    assign(paste0("[[.", cl), method, envir = globalenv())
    on.exit(try(unassign(paste0("[[.", cl), envir = globalenv()), silent = TRUE), add = TRUE)
    structure(list(), class = cl)
  }
  # EmissionsTracker present, CarbonTracker raises -> resolves to ET
  expect_identical(
    llmsim:::._emissions_tracker_class(make_faking_module("EmissionsTracker", "ET")),
    "ET"
  )
  # EmissionsTracker raises, CarbonTracker present -> falls back to CT
  expect_identical(
    llmsim:::._emissions_tracker_class(make_faking_module("CarbonTracker", "CT")),
    "CT"
  )
})

test_that("._emissions_tracker_class resolves against the real installed codecarbon", {
  skip_if(identical(Sys.getenv("LLMSIM_DISABLE_ENERGY"), "true"),
          "real codecarbon disabled during the test suite (LLMSIM_DISABLE_ENERGY)")
  skip_if(!requireNamespace("reticulate", quietly = TRUE), "reticulate not installed")
  skip_if(!reticulate::py_module_available("codecarbon"), "codecarbon not installed")
  cc <- reticulate::import("codecarbon")
  cls <- llmsim:::._emissions_tracker_class(cc)
  expect_false(is.null(cls), info = "real codecarbon must expose a resolvable tracker class")
})

# --- _measure_call_energy unit tests ---

test_that("._measure_call_energy measures energy when tracker present", {
  tr <- list()
  tr$start_task <- function(name) invisible(NULL)
  tr$stop_task  <- function(name) list(energy_consumed = 0.003)
  result <- llmsim:::._measure_call_energy(tr, function() list(rating = 1L))
  expect_equal(result$energy_kwh, 0.003)
  expect_equal(result$result$rating, 1L)
})

test_that("._measure_call_energy returns NA energy without a tracker", {
  result <- llmsim:::._measure_call_energy(NULL, function() "hello")
  expect_equal(result$result, "hello")
  expect_true(is.na(result$energy_kwh))
})

test_that("._measure_call_energy re-raises dispatch errors after stopping the task", {
  stopped <- FALSE
  tr <- list()
  tr$start_task <- function(name) invisible(NULL)
  tr$stop_task  <- function(name) { stopped <<- TRUE; list(energy_consumed = 0.003) }
  expect_error(
    llmsim:::._measure_call_energy(tr, function() stop("boom")),
    "boom"
  )
  expect_true(stopped, info = "stop_task must be called even on error")
})

# --- integration tests (full llm_simulation pipeline) ---

test_that("llm_simulation adds energy_kwh column when tracking is on", {
  design <- make_design()
  result <- run_sim(
    mock_dispatch_always_ok(list(rating = 4L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 2,
        provider = "openai",
        track_energy = "on",
        response_schema = response_schema
      )
    },
    emissions_available = TRUE,
    fake_tracker = make_fake_tracker(0.0021)
  )

  expect_true("energy_kwh" %in% names(result$data))
  expect_equal(nrow(result$data), 4)
  expect_true(all(result$data$energy_kwh == 0.0021))
})

test_that("llm_simulation records real energy_kwh with the installed codecarbon", {
  skip_if(identical(Sys.getenv("LLMSIM_DISABLE_ENERGY"), "true"),
          "real codecarbon disabled during the test suite (LLMSIM_DISABLE_ENERGY)")
  skip_if(!requireNamespace("reticulate", quietly = TRUE), "reticulate not installed")
  skip_if(!reticulate::py_module_available("codecarbon"), "codecarbon not installed")

  design <- make_design()
  # Force tracking ON (mock _emissions_available) but do NOT fake the tracker:
  # the REAL codecarbon tracker (EmissionsTracker/CarbonTracker) is created and
  # used around a mocked dispatch. This guards against a class-name regression
  # that would silently disable real energy tracking.
  slow_dispatch <- function(chat_handle, prompt, response_schema) {
    Sys.sleep(0.15)  # give codecarbon a measurable window
    list(
      parsed = list(rating = 4L),
      metadata = list(duration_ms = 150, tokens_in = 20L, tokens_out = 8L,
                      cost_usd = 0.0005, failure_reason = NA)
    )
  }
  result <- run_sim(
    slow_dispatch,
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 2,
        provider = "ollama",
        host_url = "http://localhost:11434",
        track_energy = "on",
        response_schema = response_schema
      )
    },
    emissions_available = TRUE
  )

  expect_true(all(!is.na(result$data$energy_kwh)),
              info = "real codecarbon should record a non-NA energy_kwh per call")
})

test_that("auto tracks energy for local inference (ollama)", {
  design <- make_design()
  result <- run_sim(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 1,
        provider = "ollama",
        host_url = "http://localhost:11434",
        track_energy = "auto",
        response_schema = response_schema
      )
    },
    emissions_available = TRUE,
    fake_tracker = make_fake_tracker(0.004)
  )

  expect_true(all(result$data$energy_kwh == 0.004))
})

test_that("auto skips energy tracking for remote providers", {
  design <- make_design()
  result <- run_sim(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 1,
        provider = "openai",
        track_energy = "auto",
        response_schema = response_schema
      )
    }
  )

  expect_true("energy_kwh" %in% names(result$data))
  expect_true(all(is.na(result$data$energy_kwh)))
})

test_that("track_energy = off leaves energy_kwh NA", {
  design <- make_design()
  result <- run_sim(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 1,
        provider = "ollama",
        track_energy = "off",
        response_schema = response_schema
      )
    }
  )

  expect_true(all(is.na(result$data$energy_kwh)))
})

test_that("llm_simulation warns when tracking requested but codecarbon unavailable", {
  design <- make_design()
  result <- run_sim(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      expect_warning(
        llmsim::llm_simulation(
          verbose = FALSE,
          design = design,
          iterations = 1,
          provider = "ollama",
          track_energy = "on",
          response_schema = response_schema
        ),
        "unavailable"
      )
    },
    emissions_available = FALSE
  )

  expect_true(all(is.na(result$data$energy_kwh)))
})

test_that("on + remote provider emits a local-overhead message", {
  design <- make_design()
  result <- run_sim(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      expect_message(
        llmsim::llm_simulation(
          verbose = FALSE,
          design = design,
          iterations = 1,
          provider = "openai",
          track_energy = "on",
          response_schema = response_schema
        ),
        "remote inference"
      )
    },
    emissions_available = TRUE,
    fake_tracker = make_fake_tracker(0.001)
  )

  expect_true(all(result$data$energy_kwh == 0.001))
})

# --- A.1: energy surfaced in print / summary / cost_summary ---

run_tracked_sim <- function(iterations = 2, per_call_kwh = 0.0021) {
  design <- make_design()
  run_sim(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = iterations,
        provider = "ollama",
        track_energy = "on",
        response_schema = response_schema
      )
    },
    emissions_available = TRUE,
    fake_tracker = make_fake_tracker(per_call_kwh)
  )
}

test_that("print.sim_result shows an Energy line when energy was tracked", {
  result <- run_tracked_sim()
  out <- capture.output(print(result))
  expect_true(any(grepl("Energy:", out)))
  expect_true(any(grepl("0.0084 kWh", out)), info = paste(out, collapse = "\n"))
})

test_that("print.sim_result omits the Energy line when energy is all NA", {
  design <- make_design()
  result <- run_sim(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 1,
        provider = "ollama",
        track_energy = "off",
        response_schema = response_schema
      )
    }
  )
  out <- capture.output(print(result))
  expect_false(any(grepl("Energy:", out)))
})

test_that("summary.sim_result shows an Energy line when energy was tracked", {
  result <- run_tracked_sim()
  out <- capture.output(summary(result))
  expect_true(any(grepl("Energy:", out)), info = paste(out, collapse = "\n"))
})

test_that("summary.sim_result omits the Energy line when energy is all NA", {
  design <- make_design()
  result <- run_sim(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 1,
        provider = "ollama",
        track_energy = "off",
        response_schema = response_schema
      )
    }
  )
  out <- capture.output(summary(result))
  expect_false(any(grepl("Energy:", out)))
})

test_that("print.sim_result shows per-simulation energy for combined results", {
  r1 <- run_tracked_sim(iterations = 1, per_call_kwh = 0.001)
  r2 <- run_tracked_sim(iterations = 2, per_call_kwh = 0.002)
  combined <- llmsim::combine_simulations(r1, r2)
  out <- capture.output(print(combined))
  # sim 1: 2 rows * 0.001; sim 2: 4 rows * 0.002; total 0.0100
  expect_true(any(grepl("sim 1:.*0.0020 kWh", out)), info = paste(out, collapse = "\n"))
  expect_true(any(grepl("sim 2:.*0.0080 kWh", out)), info = paste(out, collapse = "\n"))
  expect_true(any(grepl("^  Energy:.*0.0100 kWh", out)), info = paste(out, collapse = "\n"))
})

test_that("cost_summary reports total and mean energy per group and total", {
  result <- run_tracked_sim()
  cs <- llmsim::cost_summary(result)
  expect_true(all(c("total_energy_kwh", "mean_energy_kwh") %in% names(cs$summary)))
  expect_true(all(cs$summary$mean_energy_kwh == 0.0021))
  total <- cs$summary[cs$summary$group == "Total", ]
  expect_equal(total$total_energy_kwh, 4 * 0.0021)
  expect_equal(total$mean_energy_kwh, 0.0021)
})

test_that("cost_summary energy columns are NA when energy was not tracked", {
  design <- make_design()
  result <- run_sim(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 1,
        provider = "ollama",
        track_energy = "off",
        response_schema = response_schema
      )
    }
  )
  cs <- llmsim::cost_summary(result)
  expect_true(all(is.na(cs$summary$total_energy_kwh)))
  expect_true(all(is.na(cs$summary$mean_energy_kwh)))
})

test_that("cost_summary extrapolation scales total energy by the factor", {
  result <- run_tracked_sim()
  cs <- llmsim::cost_summary(result, extrapolate = 3)
  expect_equal(cs$extrapolation$total_energy_kwh, 4 * 0.0021 * 3)
  expect_equal(cs$extrapolation$mean_energy_kwh, 0.0021)
})

test_that("print.cost_summary shows the energy columns", {
  result <- run_tracked_sim()
  cs <- llmsim::cost_summary(result)
  out <- capture.output(print(cs))
  expect_true(any(grepl("total_energy", out)))
  expect_true(any(grepl("mean_energy", out)))
  expect_true(any(grepl("kWh", out)))
})

test_that("the codecarbon tracker is created with console logging switched off", {
  skip_if_not_installed("reticulate")
  received <- NULL
  logger_level <- NULL
  fake_logging <- list(
    CRITICAL = 50L,
    getLogger = function(name) list(setLevel = function(level) logger_level <<- c(name, level))
  )
  local_mocked_bindings(
    import = function(module, ...) if (module == "logging") fake_logging else list(),
    .package = "reticulate"
  )
  local_mocked_bindings(
    ._emissions_tracker_class = function(cc) function(...) { received <<- list(...); "tracker" },
    .package = "llmsim"
  )
  expect_equal(llmsim:::._create_emissions_tracker(), "tracker")
  expect_equal(received$log_level, "critical")
  expect_false(received$save_to_file)
  expect_equal(logger_level, c("codecarbon", "50"))
})
