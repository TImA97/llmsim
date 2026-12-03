# Value range of replications, input checks, messages and return classes of
# the analysis functions, and archive details.

joined_example <- function() {
  llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text")
}

test_that("replicate_simulation() uses ranges applied after the run", {
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 9L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  narrowed <- suppressMessages(llmsim::apply_value_range(example_sim, list(rating = c(2, 8))))
  rep <- suppressWarnings(suppressMessages(
    llmsim::replicate_simulation(narrowed, iterations = 1, verbose = FALSE)))
  expect_equal(rep$metadata$call_args$value_range, list(rating = c(2, 8)))
  expect_true(all(is.na(rep$data$rating)))
})

test_that("with na_rm = FALSE, SE and interval are NA where the summary is NA", {
  s <- example_sim
  s$data$rating[s$data$model == "gemma3:4b"][1] <- NA
  a <- suppressMessages(llmsim::aggregate_simulation(s, group_by = "model", na_rm = FALSE))
  first <- a[a$model == "gemma3:4b", ]
  expect_true(is.na(first$rating_agg) && is.na(first$rating_se) && is.na(first$rating_ci_lower))
  expect_false(is.na(a$rating_se[a$model == "gemma3:12b"]))
})

test_that("aggregate_simulation() warns that the formula interval belongs to the mean", {
  expect_warning(suppressMessages(
    llmsim::aggregate_simulation(example_sim, group_by = "model", fun = median)),
    "formula for the mean.*boot = TRUE")
  expect_warning(llmsim::aggregate_simulation(example_sim, group_by = "model",
                                              fun = ~ mean(x > 5)),
                 "fun = ~mean\\(x > 5\\)")
  # Not for the mean (also when passed as an object), the bootstrap, or without interval
  my_mean <- mean
  expect_no_warning(suppressMessages(llmsim::aggregate_simulation(example_sim, group_by = "model")))
  expect_no_warning(suppressMessages(llmsim::aggregate_simulation(example_sim, group_by = "model",
                                                                  fun = my_mean)))
  expect_no_warning(llmsim::aggregate_simulation(example_sim, group_by = "model", fun = median,
                                                 boot = TRUE, repetitions = 20, seed = 1,
                                                 ci_lower_bound = NULL, ci_upper_bound = NULL))
  expect_no_warning(suppressMessages(llmsim::aggregate_simulation(example_sim, group_by = "model",
                                                                  fun = median, ci_level = NULL)))
})

test_that("value-range messages show values just outside a bound exactly", {
  expect_equal(llmsim:::._fmt_value_num(9.0000001), "9.0000001")
  expect_equal(llmsim:::._fmt_value_num(0.1), "0.1")
  expect_equal(llmsim:::._fmt_value_num(1e-8), "0.00000001")
})

test_that("units with equal ratings give one warning, not one per unit", {
  j <- joined_example()
  j$data$rating[j$data$iteration == 1] <- 5L
  seen <- character()
  withCallingHandlers(llmsim::evaluate_correlations(j, "rating", "gold_rating"),
                      warning = function(w) {
                        seen <<- c(seen, conditionMessage(w))
                        invokeRestart("muffleWarning")
                      })
  expect_length(seen, 1)
  expect_match(seen, "12 of 240 units .* have the same rating or the same criterion value")
})

test_that("evaluate functions refuse text columns with a clear error", {
  j <- joined_example()
  j$data$label <- "a"
  expect_error(llmsim::evaluate_errors(j, "label", "gold_rating"),
               "llm_col 'label' must hold numbers")
  expect_error(llmsim::evaluate_correlations(j, "label", "gold_rating"),
               "llm_col 'label' must hold numbers")
})

test_that("ci_level must lie strictly between 0 and 1 in every function", {
  j <- joined_example()
  for (bad in c(0, 1)) {
    expect_error(llmsim::evaluate_correlations(j, "rating", "gold_rating", ci_level = bad),
                 "strictly between 0 and 1")
    expect_error(llmsim::boot_correlations(j, "rating", "gold_rating", ci_level = bad,
                                           n_iter = 1, repetitions = 2),
                 "strictly between 0 and 1")
    expect_error(llmsim::aggregate_simulation(example_sim, ci_level = bad),
                 "strictly between 0 and 1")
  }
})

test_that("the analysis functions return plain data frames", {
  j <- joined_example()
  expect_identical(class(llmsim::evaluate_correlations(j, "rating", "gold_rating")), "data.frame")
  expect_identical(class(llmsim::evaluate_errors(j, "rating", "gold_rating")), "data.frame")
  expect_identical(class(llmsim::missingness_report(example_sim)), "data.frame")
})

test_that("archives keep system prompt names and head each run's session info", {
  r <- example_sim
  r$metadata$call_args$system_prompt <- c(neutral = "")
  combined <- llmsim::combine_simulations(r, r, names = c("first", "second"))
  path <- file.path(withr::local_tempdir(), "a.tar.gz")
  suppressMessages(llmsim::archive_simulation(combined, path = path))
  dir <- withr::local_tempdir()
  utils::untar(path, exdir = dir)
  config <- jsonlite::read_json(list.files(dir, "config.json", recursive = TRUE, full.names = TRUE))
  expect_equal(config$runs[[1]]$system_prompt, list(neutral = ""))
  info <- readLines(list.files(dir, "session_info.txt", recursive = TRUE, full.names = TRUE))
  expect_equal(grep("^== Run", info, value = TRUE),
               c("== Run 1 (first) ==", "== Run 2 (second) =="))
})

test_that("failure reasons are shortened to one line for the warning", {
  short <- llmsim:::._short_failure_reason
  # HTTP errors: status line plus the first sentence of ellmer's detail line
  expect_equal(
    short("HTTP 429 Too Many Requests.\n\u2139 You exceeded your current quota, please check your plan. For more information, read the docs."),
    "HTTP 429 Too Many Requests. You exceeded your current quota, please check your plan.")
  # ASCII bullets, as 'cli' writes them without UTF-8
  expect_equal(short("HTTP 400 Bad Request.\ni Invalid request"),
               "HTTP 400 Bad Request. Invalid request")
  expect_equal(short("HTTP 503 Service Unavailable."), "HTTP 503 Service Unavailable.")
  # Other messages keep only their first line
  expect_equal(short("rating: could not convert 'seven'\nmore text"),
               "rating: could not convert 'seven'")
  # Long messages are cut
  long <- short(strrep("x", 200))
  expect_equal(nchar(long), 160)
  expect_match(long, "\\.\\.\\.$")
})

test_that("an error without a message is shown as such in the warning", {
  expect_equal(llmsim:::._short_failure_reason(""), "(no error message)")
  expect_equal(llmsim:::._short_failure_reason("\nsecond line"), "(no error message)")
})

test_that("flags must be TRUE or FALSE and the checkpoint folder non-empty", {
  d <- llmsim::create_design("Rate {{item}}.", items = "a", models = "m", system_prompt = "")
  schema <- ellmer::type_object(rating = ellmer::type_integer())
  for (arg in c("strip_items", "show_errors", "verbose")) {
    args <- list(d, iterations = 1, response_schema = schema)
    args[[arg]] <- NA
    expect_error(do.call(llmsim::llm_simulation, args), arg, info = arg)
  }
  expect_error(llmsim::checkpoint_options(dir = ""), "dir")
})

test_that("indentation in the prompt reaches the model as written", {
  d <- llmsim::create_design("Rate {{item}}:\n    1 = low\n    5 = high",
                             items = "A", models = "m", system_prompt = "")
  expect_equal(llmsim::show_prompts(d), "Rate A:\n    1 = low\n    5 = high")
})

test_that("the double-space warning ignores indentation and line ends", {
  expect_no_warning(llmsim::create_design(
    "Rate {{item}}:\n```json\n{\n  \"rating\": 5\n}\n```  \nThanks",
    items = "A", models = "m", system_prompt = ""))
  expect_warning(llmsim::create_design("Rate {{example}} this {{item}}", items = "A",
                                       models = "m", system_prompt = "",
                                       factors = list(example = c("", "x"))),
                 "two or more spaces in a row")
})
