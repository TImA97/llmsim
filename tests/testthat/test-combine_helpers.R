# Helpers of combine_simulations()

test_that("._new_simulation_ids continues after the highest number in use", {
  tagged <- list(list(data = data.frame(simulation_id = c("simulation_2", "simulation_5", "pilot"))))
  expect_equal(llmsim:::._new_simulation_ids(tagged, 2, NULL),
               c("simulation_6", "simulation_7"))
  expect_equal(llmsim:::._new_simulation_ids(list(), 2, NULL),
               c("simulation_1", "simulation_2"))
  expect_equal(llmsim:::._new_simulation_ids(tagged, 0, NULL), character(0))
  expect_equal(llmsim:::._new_simulation_ids(list(), 1, "main"), "main")
  expect_error(llmsim:::._new_simulation_ids(list(), 2, "main"), "length 2")
})

test_that("._next_simulation_id numbers a new run after the existing ones", {
  # no simulation_id column yet: the base run is 1, the new run is 2
  expect_equal(llmsim:::._next_simulation_id(data.frame(x = 1)), "simulation_2")
  # plain IDs: the number follows the highest one in use
  plain <- data.frame(simulation_id = c("simulation_2", "simulation_1", "simulation_2"))
  expect_equal(llmsim:::._next_simulation_id(plain), "simulation_3")
  # custom names do not take part in the number sequence
  mixed <- data.frame(simulation_id = c("pilot", "simulation_2"))
  expect_equal(llmsim:::._next_simulation_id(mixed), "simulation_3")
  # only custom names: the new ID is numbered by the number of runs
  named <- data.frame(simulation_id = c("pilot", "main", "pilot"))
  expect_equal(llmsim:::._next_simulation_id(named), "simulation_3")
  # a factor column (as restored by combine_simulations) gives the same ID
  fac <- data.frame(simulation_id = factor(c("simulation_1", "simulation_2")))
  expect_equal(llmsim:::._next_simulation_id(fac), "simulation_3")
})

test_that("._flatten_runs opens combined inputs down to one entry per run", {
  df1 <- data.frame(condition_id = 1); df2 <- data.frame(condition_id = 2)
  is_grid <- function(el) is.data.frame(el) && "condition_id" %in% names(el)
  # a single run, then a combined input with two runs
  out <- llmsim:::._flatten_runs(list(df1, list(df2, df1)), is_grid)
  expect_length(out, 3)
  expect_identical(out[[2]], df2)
  # NULL entries (a run without energy blocks) are kept as runs
  is_frame <- function(el) is.null(el) || is.data.frame(el)
  expect_length(llmsim:::._flatten_runs(list(NULL, list(df1, NULL)), is_frame), 3)
  # entries recognized as one run are not opened, even though they are lists
  args <- list(items = "a", prompt = "p")
  expect_identical(llmsim:::._flatten_runs(list(args, list(args, args)),
                                           function(el) is.list(el) && "items" %in% names(el)),
                   list(args, args, args))
})

test_that("._flatten_one_level splices the values of combined inputs", {
  expect_identical(llmsim:::._flatten_one_level(list(1, 2)), list(1, 2))
  expect_identical(llmsim:::._flatten_one_level(list(list(1, 2), list(3))), list(1, 2, 3))
  expect_identical(llmsim:::._flatten_one_level(list(1, list(2, 3))), list(1, 2, 3))
})

test_that("._check_same_columns ignores simulation_id and honors force_join", {
  a <- list(data = data.frame(model = 1, rating = 2))
  b <- list(data = data.frame(model = 1, rating = 2, simulation_id = "x"))
  c <- list(data = data.frame(model = 1, extra = 3))
  expect_null(llmsim:::._check_same_columns(list(a, b), c("a", "b"), FALSE))
  expect_error(llmsim:::._check_same_columns(list(a, c), c("first", "second"), FALSE),
               "first: missing extra\n  second: missing rating")
  expect_null(llmsim:::._check_same_columns(list(a, c), c("a", "c"), TRUE))
})

test_that("._combined_value_range has one entry per run, or NULL without ranges", {
  single <- list(call_args = list(prompt = "p"), value_range = list(rating = c(1, 5)))
  none <- list(call_args = list(prompt = "p"))
  combined <- list(call_args = list(list(prompt = "p"), list(prompt = "q")))
  vr <- llmsim:::._combined_value_range(list(single, combined))
  expect_length(vr, 3)
  expect_equal(vr[[1]], list(rating = c(1, 5)))
  expect_null(llmsim:::._combined_value_range(list(none, combined)))
})

test_that("every metadata field of a run has a merge rule, so none is lost", {
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 3L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  d <- llmsim::create_design("Rate {{item}}.", items = c("a", "b"), models = "m",
                             system_prompt = "")
  res <- llmsim::llm_simulation(d, iterations = 1, verbose = FALSE,
                                value_range = list(rating = c(1, 5)),
                                response_schema = ellmer::type_object(rating = ellmer::type_integer()))
  res <- llmsim::join_criterion(res, data.frame(item_text = c("a", "b"), gold = 1:2),
                                key_col = "item_text")
  merged_separately <- c("simulation_ids", "value_range", "criterion_cols",
                         "criterion_col_renames")
  expect_setequal(setdiff(names(res$metadata), merged_separately),
                  intersect(names(res$metadata), names(llmsim:::._metadata_layout)))
  # and indeed all of them are in the combined result
  combined <- llmsim::combine_simulations(res, res)
  expect_true(all(names(res$metadata) %in% names(combined$metadata)))
})

test_that("._combine_metadata stops when run IDs and runs do not line up", {
  sims <- list(example_sim, example_sim)
  expect_error(
    llmsim:::._combine_metadata(sims, list(list(), list()), list(list("a"), list("b", "c"))),
    "3 simulation IDs for 2 runs"
  )
})

test_that("combine_simulations names the input that is not a result", {
  expect_error(llmsim::combine_simulations(example_sim, data.frame(x = 1)),
               "Input 2 is of class 'data.frame', not a sim_result")
})

# --- one argument list per run ------------------------------------------------

test_that("._is_run_call_args tells one run's arguments from a list of runs", {
  run <- example_sim$metadata$call_args
  expect_true(llmsim:::._is_run_call_args(run))
  expect_false(llmsim:::._is_run_call_args(list(run, run)))
  expect_false(llmsim:::._is_run_call_args(list(simulation_1 = run, pilot = run)))
  expect_false(llmsim:::._is_run_call_args(NULL))
  expect_false(llmsim:::._is_run_call_args("prompt"))
  # still recognized when the item texts are gone, kept as an empty entry
  # or removed altogether
  expect_true(llmsim:::._is_run_call_args(llmsim::remove_items(example_sim)$metadata$call_args))
  no_items <- run; no_items$items <- NULL
  expect_false("items" %in% names(no_items))
  expect_true(llmsim:::._is_run_call_args(no_items))
})

test_that("._call_args_by_run gives one entry per run for every kind of result", {
  run <- example_sim$metadata$call_args
  expect_identical(llmsim:::._call_args_by_run(run), list(run))
  expect_identical(llmsim:::._call_args_by_run(list(run, run)), list(run, run))
  expect_identical(llmsim:::._call_args_by_run(NULL), list())
  combined <- llmsim::combine_simulations(example_sim, example_sim,
                                          combine_simulations(example_sim, example_sim))
  expect_length(llmsim:::._call_args_by_run(combined$metadata$call_args), 4)
})

test_that("._factor_names gives the design factor names of every result", {
  expect_equal(llmsim:::._factor_names(example_sim$metadata), "example")
  combined <- llmsim::combine_simulations(example_sim, example_sim)
  expect_equal(llmsim:::._factor_names(combined$metadata), "example")
  # a run without factors
  res <- structure(list(
    data = data.frame(model = "m", item_id = 1:2, iteration = 1L, rating = 1:2),
    metadata = list(call_args = list(prompt = "Rate {{item}}.", items = c("a", "b"),
                                     factors = list(), models = "m"))
  ), class = "sim_result")
  expect_identical(llmsim:::._factor_names(res$metadata), character(0))
})

test_that("run IDs equal to call_args entry names do not confuse the rule", {
  a <- llmsim::combine_simulations(example_sim, example_sim, names = c("prompt", "items"))
  expect_null(names(a$metadata$call_args))
  b <- llmsim::combine_simulations(a, example_sim, names = "models")
  expect_length(llmsim:::._call_args_by_run(b$metadata$call_args), 3)
  expect_equal(unlist(b$metadata$simulation_ids), c("prompt", "items", "models"))
})
