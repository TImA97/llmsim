# Tests for value_range: argument validation, run-time rejection,
# checkpoint/hash behavior, apply_value_range(), and the reporting
# additions in missingness_report(), print() and summary().

response_schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating")
)

# --- Mock helpers (same pattern as test-simulation_integration.R) ---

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

# Dispatch mock: one full parsed answer per call, in call order. Every
# call offers a failure_response; the pipeline keeps it only for rejected rows.
mock_dispatch_parsed <- function(parsed_list) {
  n <- 0L
  function(chat_handle, prompt, response_schema) {
    n <<- n + 1L
    p <- parsed_list[[min(n, length(parsed_list))]]
    raw <- paste0("{",
                  paste(sprintf('" %s": %s', names(p),
                                vapply(p, as.character, character(1))),
                        collapse = ", "),
                  "}")
    list(parsed = p,
         metadata = list(duration_ms = 50, tokens_in = 20L, tokens_out = 4L,
                         cost_usd = 0.001, failure_reason = NA,
                         failure_response = gsub('" ', '"', raw, fixed = TRUE)))
  }
}

# Shorthand for the single-rating schema: one integer per call.
mock_dispatch_seq <- function(values) {
  mock_dispatch_parsed(lapply(values, function(v) list(rating = v)))
}

make_design <- function(n_items) {
  llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = paste0("item ", seq_len(n_items)),
    models = "m1",
    system_prompt = "You are a rater."
  )
}

# One full mocked run; `values` are the parsed ratings, one per call.
run_vr <- function(values, value_range, schema = response_schema, ...) {
  run_with_mock(
    mock_dispatch_seq(values),
    suppressWarnings(llmsim::llm_simulation(
      design = make_design(length(values)),
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = schema,
      value_range = value_range,
      verbose = FALSE,
      ...
    ))
  )
}

# --- Argument validation -----------------------------------------------------

test_that("value_range structure is validated", {
  vrs <- llmsim:::._validate_value_range_structure
  expect_null(vrs(NULL))
  expect_equal(vrs(list(rating = c(1L, 9L))), list(rating = c(1, 9)))
  expect_error(vrs(c(1, 9)), "named list")
  # list() means "no check", like NULL
  expect_null(vrs(list()))
  expect_error(vrs(list(c(1, 9))), "named list")
  expect_error(vrs(list(rating = c(1, 9), rating = c(2, 3))), "named list")
  expect_error(vrs(list(rating = 9)), "exactly two numbers")
  expect_error(vrs(list(rating = c(1, 9, 20))), "exactly two numbers")
  expect_error(vrs(list(rating = c(NA, NA))), "at least one")
  expect_error(vrs(list(rating = c(9, 1))), "minimum")
  expect_error(vrs(list(rating = c(Inf, 9))), "exactly two numbers")
})

test_that("value_range is validated against the response schema", {
  # unknown field
  expect_error(run_vr(c(1L), list(score = c(1, 9))), "unknown field")

  text_schema <- ellmer::type_object(
    word = ellmer::type_string("A word"),
    choice = ellmer::type_enum(values = c("a", "b")),
    flag = ellmer::type_boolean("A flag"),
    nums = ellmer::type_array(ellmer::type_integer())
  )
  expect_error(run_vr(c("x"), list(word = c(1, 9)), schema = text_schema),
               "type_enum")
  expect_error(run_vr(c("x"), list(choice = c(1, 9)), schema = text_schema),
               "type_enum")
  expect_error(run_vr(c(TRUE), list(flag = c(1, 9)), schema = text_schema),
               "type_integer")
  expect_error(run_vr(list(1L), list(nums = c(1, 9)), schema = text_schema),
               "type_integer")
})

test_that("value_range works with the default rating schema", {
  res <- run_with_mock(
    mock_dispatch_seq(c(0L, 5L)),
    suppressWarnings(llmsim::llm_simulation(
      design = make_design(2), iterations = 1, provider = "ollama",
      value_range = list(rating = c(1, 9)), verbose = FALSE
    ))
  )
  expect_equal(res$data$rating, c(NA_integer_, 5L))
})

# --- Run-time rejection ------------------------------------------------------

test_that("out-of-range answers become NA with a reason and keep failure_response", {
  res <- run_vr(c(0L, 1L, 9L, 10L), list(rating = c(1, 9)))
  d <- res$data
  # bounds inclusive: 1 and 9 are kept, 0 and 10 are rejected
  expect_equal(d$rating, c(NA_integer_, 1L, 9L, NA_integer_))
  expect_equal(d$failure_reason[1],
               "Field 'rating': 0 is outside the value range 1 to 9")
  expect_equal(d$failure_reason[4],
               "Field 'rating': 10 is outside the value range 1 to 9")
  expect_true(all(is.na(d$failure_reason[2:3])))
  # the model's answer is kept only for the rejected rows
  expect_equal(d$failure_response[1], '{"rating": 0}')
  expect_equal(d$failure_response[4], '{"rating": 10}')
  expect_true(all(is.na(d$failure_response[2:3])))
  # range rejections trigger no retries
  expect_true(all(d$number_of_retries == 0))
  # the applied range is recorded in the metadata
  expect_equal(res$metadata$value_range, list(rating = c(1, 9)))
})

test_that("runs without a value_range keep the old metadata shape", {
  res <- run_vr(c(0L, 1L, 9L, 10L), NULL)
  expect_equal(res$data$rating, c(0L, 1L, 9L, 10L))
  expect_true(all(is.na(res$data$failure_reason)))
  expect_null(res$metadata$value_range)
})

test_that("open-ended ranges reject only the bounded side", {
  res <- run_vr(c(-1L, 0L, 100L), list(rating = c(0, NA)))
  expect_equal(res$data$rating, c(NA_integer_, 0L, 100L))
  expect_equal(res$data$failure_reason[1],
               "Field 'rating': -1 is below the minimum 0")

  res <- run_vr(c(5L, 6L), list(rating = c(NA, 5)))
  expect_equal(res$data$rating, c(5L, NA_integer_))
  expect_equal(res$data$failure_reason[2],
               "Field 'rating': 6 is above the maximum 5")
})

test_that("decimal values and bounds are formatted plainly", {
  schema <- ellmer::type_object(confidence = ellmer::type_number("Confidence"))
  res <- run_with_mock(
    mock_dispatch_parsed(list(list(confidence = 2.5), list(confidence = 2.4))),
    suppressWarnings(llmsim::llm_simulation(
      design = make_design(2), iterations = 1, provider = "ollama",
      host_url = "http://localhost:11434", response_schema = schema,
      value_range = list(confidence = c(0, 2.4)), verbose = FALSE
    ))
  )
  expect_equal(res$data$confidence, c(NA_real_, 2.4))
  expect_equal(res$data$failure_reason[1],
               "Field 'confidence': 2.5 is outside the value range 0 to 2.4")
})

test_that("type problems and range problems are reported together", {
  schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating"),
    confidence = ellmer::type_number("Confidence")
  )
  res <- run_with_mock(
    mock_dispatch_parsed(list(
      list(rating = "seven", confidence = 11),
      list(rating = 4L, confidence = 2)
    )),
    suppressWarnings(llmsim::llm_simulation(
      design = make_design(2), iterations = 1, provider = "ollama",
      host_url = "http://localhost:11434", response_schema = schema,
      value_range = list(confidence = c(0, 10)), verbose = FALSE
    ))
  )
  d <- res$data
  expect_true(is.na(d$rating[1]) && is.na(d$confidence[1]))
  expect_match(d$failure_reason[1], "could not convert 'seven' to integer")
  expect_match(d$failure_reason[1],
               "Field 'confidence': 11 is outside the value range 0 to 10")
  # the valid call keeps both fields
  expect_equal(d$rating[2], 4L)
  expect_equal(d$confidence[2], 2)
  expect_true(is.na(d$failure_reason[2]))
  # failure_response is kept for the doubly rejected call
  expect_false(is.na(d$failure_response[1]))
})

# --- Checkpoints and the call-arguments hash ---------------------------------

test_that("value_range = NULL hashes like a missing entry", {
  base_args <- list(prompt = "Rate {{item}}.", items = "a", factors = list(),
                    models = "m1", provider = "ollama", host_url = NULL,
                    system_prompt = "s", iterations = 1,
                    response_schema = response_schema, seeds = NULL,
                    max_retries = 3L, backoff_base = 2, backoff_max = 60,
                    ellmer_params = NULL, delay = 0, track_energy = "auto",
                    strip_items = FALSE, call_order = "grid")
  h_base <- llmsim:::._hash_call_args(base_args)

  with_null <- base_args
  with_null$value_range <- NULL
  expect_identical(h_base, llmsim:::._hash_call_args(with_null))

  with_range <- base_args
  with_range$value_range <- llmsim:::._validate_value_range_structure(
    list(rating = c(1L, 9L)))
  expect_false(identical(h_base, llmsim:::._hash_call_args(with_range)))

  # integer and double bounds describe the same rule once normalized
  same_range <- base_args
  same_range$value_range <- list(rating = c(1, 9))
  expect_identical(llmsim:::._hash_call_args(with_range),
                   llmsim:::._hash_call_args(same_range))
})

test_that("changing value_range on resume is refused, keeping it resumes", {
  tdir <- tempfile("vrckpt")
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)
  vals <- c(0L, 1L, 9L, 10L)

  res1 <- run_vr(vals, list(rating = c(1, 9)), checkpoint = checkpoint_options(dir = tdir, cleanup = FALSE))
  expect_equal(res1$metadata$call_args$value_range, list(rating = c(1, 9)))

  # same range again: the checkpoint resumes (all calls already saved)
  res2 <- run_vr(vals, list(rating = c(1, 9)), checkpoint = checkpoint_options(dir = tdir, cleanup = FALSE))
  expect_equal(nrow(res2$data), 4L)

  # stricter range: refused, the calls of the interrupted run must match
  expect_error(run_vr(vals, list(rating = c(1, 5)), checkpoint = checkpoint_options(dir = tdir)),
               "belongs to a run with other settings")
})

test_that("continue_simulation reuses the stored value_range", {
  tdir <- tempfile("vrcont")
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  run_vr(c(0L, 5L), list(rating = c(1, 9)), checkpoint = checkpoint_options(dir = tdir, cleanup = FALSE))
  res <- run_with_mock(
    mock_dispatch_seq(c(0L, 5L)),
    suppressWarnings(suppressMessages(
      llmsim::continue_simulation(tdir, verbose = FALSE)))
  )
  expect_equal(nrow(res$data), 2L)
  expect_equal(res$data$rating, c(NA_integer_, 5L))
})

# --- extend_simulation / replicate_simulation --------------------------------

test_that("extend_simulation reuses the stored value_range", {
  base <- run_vr(c(0L, 1L, 9L, 10L), list(rating = c(1, 9)))
  ext <- run_with_mock(
    mock_dispatch_seq(c(10L, 0L, 5L, 7L)),
    suppressWarnings(suppressMessages(
      llmsim::extend_simulation(base, iterations = 1, verbose = FALSE)))
  )
  expect_equal(nrow(ext$data), 8L)
  new_rows <- ext$data$simulation_id == "simulation_2"
  expect_equal(ext$data$rating[new_rows], c(NA_integer_, NA_integer_, 5L, 7L))
  expect_equal(ext$metadata$call_args[[2]]$value_range, list(rating = c(1, 9)))
})

test_that("replicate_simulation reuses the stored value_range", {
  base <- run_vr(c(0L, 5L), list(rating = c(1, 9)))
  rep1 <- run_with_mock(
    mock_dispatch_seq(c(10L, 3L)),
    suppressWarnings(suppressMessages(
      llmsim::replicate_simulation(base, verbose = FALSE)))
  )
  expect_equal(rep1$data$rating, c(NA_integer_, 3L))
  expect_match(rep1$data$failure_reason[1],
               "Field 'rating': 10 is outside the value range 1 to 9")
})

# --- apply_value_range -------------------------------------------------------

test_that("apply_value_range matches the run-time rejection pattern", {
  res <- run_vr(c(0L, 1L, 9L, 10L), NULL)
  run_res <- run_vr(c(0L, 1L, 9L, 10L), list(rating = c(1, 9)))

  expect_message(out <- llmsim::apply_value_range(res, list(rating = c(1, 9))),
                 "2 values are outside the value range")
  expect_equal(out$data$rating, run_res$data$rating)
  expect_equal(out$data$failure_reason, run_res$data$failure_reason)
  # failure_response is not touched: it stays NA (the run had no failures)
  expect_true(all(is.na(out$data$failure_response)))
  # the applied ranges are recorded
  expect_equal(out$metadata$value_range, list(rating = c(1, 9)))
})

test_that("apply_value_range does not change the object you pass in", {
  res <- run_vr(c(0L, 1L, 9L, 10L), NULL)
  invisible(suppressMessages(llmsim::apply_value_range(res,
                                                       list(rating = c(1, 9)))))
  expect_equal(res$data$rating, c(0L, 1L, 9L, 10L))
  expect_true(all(is.na(res$data$failure_reason)))
  expect_null(res$metadata$value_range)
})

test_that("apply_value_range only gets stricter, never restores rejected values", {
  run_res <- run_vr(c(0L, 1L, 9L, 10L), list(rating = c(1, 9)))
  wide <- suppressMessages(llmsim::apply_value_range(run_res,
                                                     list(rating = c(0, 20))))
  expect_equal(wide$data$rating, c(NA_integer_, 1L, 9L, NA_integer_))
})

test_that("apply_value_range validates its input and the stored schema", {
  res <- run_vr(c(0L, 1L, 9L, 10L), NULL)
  expect_error(llmsim::apply_value_range(res, NULL), "needs a value_range")
  expect_error(llmsim::apply_value_range(res, list(score = c(1, 9))),
               "unknown field")
  expect_error(llmsim::apply_value_range(res, list(rating = c(9, 1))), "minimum")
  expect_error(llmsim::apply_value_range(data.frame(x = 1), list(x = c(1, 2))),
               "sim_result")
})

test_that("apply_value_range checks every run of a combined result", {
  base <- run_vr(c(0L, 1L, 9L, 10L), NULL)
  ext <- run_with_mock(
    mock_dispatch_seq(c(0L, 1L, 9L, 10L)),
    suppressMessages(llmsim::extend_simulation(base, iterations = 1,
                                               verbose = FALSE))
  )
  out <- suppressMessages(llmsim::apply_value_range(ext, list(rating = c(1, 9))))
  # runs share the simulation_id column; both runs are checked
  expect_equal(sum(is.na(out$data$rating)), 4L)
  expect_equal(sum(grepl("is outside the value range 1 to 9",
                         out$data$failure_reason)), 4L)
})

# --- Reporting ---------------------------------------------------------------

test_that("missingness_report counts out-of-range calls separately", {
  res <- run_vr(c(0L, 1L, 9L, 10L), NULL)
  out <- suppressMessages(llmsim::apply_value_range(res, list(rating = c(1, 9))))

  mr <- llmsim::missingness_report(out)
  expect_true("n_out_of_range" %in% names(mr))
  expect_equal(sum(mr$n_out_of_range), 2L)
  expect_equal(sum(mr$n_na), 2L)  # rejected values are missing responses too

  mr0 <- llmsim::missingness_report(res)
  expect_equal(sum(mr0$n_out_of_range), 0L)
})

test_that("print and summary mention rejected values only when there are any", {
  res <- run_vr(c(0L, 1L, 9L, 10L), list(rating = c(1, 9)))
  out <- capture.output(print(res))
  # The rejected calls are part of the failed calls: indented below the total
  total <- grep("^ *Total failed calls", out)
  expect_match(out[total], "Total failed calls *: 2 of 4 \\(50.0%\\)")
  expect_identical(trimws(out[total + 1]), "outside value_range: 2 of these 2")
  expect_gt(nchar(sub("o.*", "", out[total + 1])), nchar(sub("T.*", "", out[total])))
  expect_output(summary(res), "Values outside value_range *: 2 of 4 calls")

  plain <- run_vr(c(0L, 1L, 9L, 10L), NULL)
  expect_false(any(grepl("outside value_range", capture.output(print(plain)))))
  expect_false(any(grepl("Values outside value_range", capture.output(summary(plain)))))
})


# --- Recording, combining, extending -----------------------------------------

test_that("only the package's own wording counts as an out-of-range value", {
  d <- data.frame(failure_reason = c(
    "HTTP 400: max_tokens is above the maximum of 8192",
    "Field 'rating': 12 is outside the value range 1 to 9",
    "timeout; Field 'confidence': -0.5 is below the minimum 0",
    NA
  ))
  expect_equal(llmsim:::._out_of_range_rows(d), c(FALSE, TRUE, TRUE, FALSE))
})

test_that("repeated checks record the rule that is in force", {
  res <- run_vr(c(1L, 5L, 9L, 12L), list(rating = c(1, 10)))
  expect_equal(res$metadata$value_range, list(rating = c(1, 10)))
  r2 <- suppressMessages(llmsim::apply_value_range(res, list(rating = c(1, 8))))
  r3 <- suppressMessages(llmsim::apply_value_range(r2, list(rating = c(2, NA))))
  expect_equal(r3$data$rating, c(NA, 5L, NA, NA))
  expect_equal(r3$metadata$value_range, list(rating = c(2, 8)))
})

test_that("combine_simulations keeps one value-range rule per run", {
  checked <- suppressMessages(
    llmsim::apply_value_range(run_vr(c(1L, 9L), NULL), list(rating = c(1, 8))))
  plain <- run_vr(c(1L, 9L), NULL)
  cmb <- suppressWarnings(llmsim::combine_simulations(checked, plain))
  expect_equal(cmb$metadata$value_range, list(list(rating = c(1, 8)), NULL))
  # A combined input without ranges still counts its runs
  cmb2 <- suppressWarnings(llmsim::combine_simulations(
    suppressWarnings(llmsim::combine_simulations(plain, plain)), checked))
  expect_equal(cmb2$metadata$value_range, list(NULL, NULL, list(rating = c(1, 8))))
  # Without any range the field is left out
  expect_null(suppressWarnings(llmsim::combine_simulations(plain, plain))$metadata$value_range)
})

test_that("extend_simulation checks new calls with a range applied afterwards", {
  base <- suppressMessages(
    llmsim::apply_value_range(run_vr(c(1L, 9L), NULL), list(rating = c(1, 8))))
  run_with_mock(
    mock_dispatch_seq(c(9L, 2L)),
    expect_warning(
      ext <- suppressMessages(llmsim::extend_simulation(base, iterations = 1,
                                                        verbose = FALSE)),
      "outside the value range 1 to 8"
    )
  )
  new_rows <- ext$data$simulation_id == "simulation_2"
  expect_equal(ext$data$rating[new_rows], c(NA, 2L))
  expect_equal(ext$metadata$value_range,
               list(list(rating = c(1, 8)), list(rating = c(1, 8))))
})

test_that("extend_simulation with value_range = list() checks no ranges", {
  base <- run_vr(c(1L, 9L), list(rating = c(1, 8)))
  ext <- run_with_mock(
    mock_dispatch_seq(c(9L, 2L)),
    suppressMessages(llmsim::extend_simulation(base, iterations = 1,
                                               value_range = list(), verbose = FALSE))
  )
  new_rows <- ext$data$simulation_id == "simulation_2"
  expect_equal(ext$data$rating[new_rows], c(9L, 2L))
})

test_that("extend_simulation explains a stored range the new schema lacks", {
  base <- run_vr(c(1L, 9L), list(rating = c(1, 8)))
  new_schema <- ellmer::type_object(score = ellmer::type_integer())
  expect_error(
    llmsim::extend_simulation(base, response_schema = new_schema, verbose = FALSE),
    "value_range of the existing result checks field\\(s\\) that the new response_schema does not have: rating"
  )
})

test_that("the order of value_range entries does not change the hash", {
  ca <- run_vr(c(1L, 9L), NULL)$metadata$call_args
  ca1 <- ca; ca2 <- ca
  ca1$value_range <- list(a = c(1, 2), b = c(3, 4))
  ca2$value_range <- list(b = c(3, 4), a = c(1, 2))
  expect_identical(llmsim:::._hash_call_args(ca1), llmsim:::._hash_call_args(ca2))
})

test_that("value_range follows response_schema in llm_simulation()", {
  args <- names(formals(llmsim::llm_simulation))
  expect_equal(match("value_range", args), match("response_schema", args) + 1)
})

test_that("open ends are written as null in config.json", {
  json <- jsonlite::toJSON(llmsim:::._value_range_json(list(confidence = c(0, NA))),
                           auto_unbox = TRUE)
  expect_equal(as.character(json), '{"confidence":[0,null]}')
})
