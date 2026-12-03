
test_that("create_design() warns about repeated spaces in the filled prompts", {
  expect_warning(
    create_design("Rate {{item}} {{ex}} now.", items = c("a", "b"), models = "m",
                  system_prompt = "", factors = list(ex = c(none = "", some = "slowly"))),
    "2 of 4 prompts.*ex = \"\""
  )
  expect_warning(create_design("Rate  {{item}}.", items = "a", models = "m",
                               system_prompt = ""), "two or more spaces")
  expect_warning(create_design("Rate {{item}} now.", items = "a ", models = "m",
                               system_prompt = ""), "1 item\\(s\\)")
  # line breaks and a level that carries its own space are fine
  expect_no_warning(create_design("Rate {{item}}.\n\nAnswer {{ex}}now.", items = "a",
                                  models = "m", system_prompt = "",
                                  factors = list(ex = c("", "slowly "))))
  # a design without factors
  expect_no_warning(create_design("Rate {{item}}.", items = c("a", "b"),
                                  models = c("m", "n"), system_prompt = ""))
})

test_that("the whitespace check fills {{model}} and {{system_prompt}}", {
  expect_no_error(d <- create_design("Rate {{item}} as {{model}} ({{system_prompt}}).",
                                     items = "a", models = "m1", system_prompt = "sp"))
  expect_equal(show_prompts(d), "Rate a as m1 (sp).")
  expect_warning(create_design("Rate {{item}} {{system_prompt}} now.", items = "a",
                               models = "m", system_prompt = c("", "x")),
                 "1 of 2 prompts")
})

test_that("factor names must be unique", {
  expect_error(
    create_design("Rate {{item}} {{s}}", "a", "m", "",
                  factors = list(s = c("x", "y"), s = c("p", "q"))),
    "Must have unique names")
})

test_that("level names must be unique and given for all levels or none", {
  long <- function(i) paste("A long example sentence number", i)
  expect_error(create_design("Rate {{item}} {{ex}}", "a", "m", "",
                             factors = list(ex = c(x = long(1), x = long(2)))),
               "level names of factor 'ex' must be unique and non-empty")
  expect_error(create_design("Rate {{item}} {{ex}}", "a", "m", "",
                             factors = list(ex = c(x = long(1), long(2)))),
               "name all levels or none")
  d <- create_design("Rate {{item}} {{ex}}", "a", "m", "",
                     factors = list(ex = c(x = long(1), y = long(2))))
  expect_equal(d$metadata$factor_labels$ex, c("x", "y"))
})

test_that("item_text and filled_prompt cannot be factor names", {
  for (nm in c("item_text", "filled_prompt")) {
    factors <- stats::setNames(list(c("x", "y")), nm)
    expect_error(create_design(paste0("Rate {{item}} {{", nm, "}}"), "a", "m", "",
                               factors = factors),
                 paste0(nm, " conflict with reserved"))
  }
})

test_that("factors need usable names, at least one level and no NA level", {
  expect_error(create_design("Rate {{item}} {{my style}}", "a", "m", "",
                             factors = list(`my style` = "x")),
               "cannot be used as a \\{\\{placeholder\\}\\}.*'my.style'")
  expect_error(create_design("Rate {{item}} {{ex}}", "a", "m", "",
                             factors = list(ex = character(0))),
               "factor 'ex' has no levels")
  expect_error(create_design("Rate {{item}} {{ex}}", "a", "m", "",
                             factors = list(ex = c("x", NA))),
               "missing \\(NA\\) level")
  expect_no_error(create_design("Rate {{item}} {{scale_max}} {{ex.v2}}", "a", "m", "",
                                factors = list(scale_max = c(5, 9), ex.v2 = c("x", "y"))))
})

test_that("duplicated long system prompts share the label of the first", {
  lp <- strrep("You are a careful rater. ", 3)
  expect_warning(d <- llmsim::create_design("Rate {{item}}.", items = "A", models = "m",
                                            system_prompt = c(first = lp, second = lp)),
                 "cannot be told apart")
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  res <- llmsim::llm_simulation(d, iterations = 1, verbose = FALSE,
                                response_schema = ellmer::type_object(rating = ellmer::type_integer()))
  expect_equal(levels(res$data$system_prompt), "first")
  expect_equal(as.character(res$data$system_prompt), c("first", "first"))
  expect_equal(nrow(res$metadata$factor_mappings$system_prompt), 1)
})
