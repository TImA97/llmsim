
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
