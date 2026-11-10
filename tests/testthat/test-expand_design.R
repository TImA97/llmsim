design <- create_design(
  prompt = "Rate {{item}} on a scale. {{example}}",
  items = c("happy day", "dark cloud", "bright smile"),
  models = c("model_a", "model_b"),
  system_prompt = "You are a rater.",
  factors = list(example = c("", "Examples: vacation is 5."))
)

test_that("expand_design returns correct number of rows", {
  expanded <- expand_design(design)
  expect_equal(nrow(expanded), nrow(design$design))
})

test_that("expand_design includes item_text column with correct values", {
  expanded <- expand_design(design)
  expect_true("item_text" %in% names(expanded))
  expect_equal(
    sort(expanded$item_text),
    sort(design$metadata$items[expanded$item_id])
  )
})

test_that("expand_design with include_prompts = TRUE adds filled_prompt", {
  expanded <- expand_design(design, include_prompts = TRUE)
  expect_true("filled_prompt" %in% names(expanded))
  expect_equal(length(expanded$filled_prompt), nrow(expanded))
})

test_that("expand_design with include_prompts = FALSE omits filled_prompt", {
  expanded <- expand_design(design, include_prompts = FALSE)
  expect_false("filled_prompt" %in% names(expanded))
})

test_that("expand_design throws on non-sim_design input", {
  expect_error(expand_design("not a design"), "sim_design")
  expect_error(expand_design(123), "sim_design")
})

test_that("write_design_csv creates a file", {
  tmp <- tempfile(fileext = ".csv")
  write_design_csv(design, path = tmp)
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("write_design_csv file reloads and matches expand_design output", {
  tmp <- tempfile(fileext = ".csv")
  write_design_csv(design, path = tmp)
  loaded <- read.csv(tmp)
  expected <- expand_design(design)
  expect_equal(nrow(loaded), nrow(expected))
  expect_equal(ncol(loaded), ncol(expected))
  expect_equal(sort(loaded$item_text), sort(expected$item_text))
  unlink(tmp)
})

test_that("write_design_csv throws on invalid path", {
  expect_error(write_design_csv(design, path = 123))
  expect_error(write_design_csv(design, path = c("a", "b")))
})

# --- labels = TRUE -----------------------------------------------------------

labelled_design <- function() {
  llmsim::create_design(
    prompt = "Rate {{item}} {{style}}. {{ex}}{{amount}} {{note}}",
    items = c("one", "two"),
    models = c("zeta", "alpha"),
    system_prompt = c(neutral = "", expert = "You are an experienced and careful rater."),
    factors = list(
      style = c("formal", "casual"),
      ex = c(none = "", long = "Examples of words that would get a rating of 1 are grain. "),
      amount = c(5, 7),
      note = c("", strrep("A long unnamed level. ", 2))
    )
  )
}

test_that("labels = TRUE shows long texts as labels and keeps short ones", {
  d <- labelled_design()
  e <- expand_design(d, labels = TRUE)
  expect_equal(levels(e$system_prompt), c("neutral", "expert"))
  expect_equal(levels(e$ex), c("none", "long"))
  expect_equal(levels(e$note), c("note_1", "note_2"))
  expect_equal(levels(e$style), c("formal", "casual"))
  expect_true(is.numeric(e$amount))
  expect_equal(levels(e$model), c("zeta", "alpha"))
  # item texts and prompts keep the full text
  full <- expand_design(d)
  expect_equal(e$item_text, full$item_text)
  expect_equal(e$filled_prompt, full$filled_prompt)
  expect_match(e$filled_prompt[nrow(e)], "rating of 1 are grain", fixed = TRUE)
})

test_that("labels = FALSE gives the full texts, as before", {
  d <- labelled_design()
  e <- expand_design(d)
  expect_identical(e[, names(d$design)], d$design)
})

test_that("labelled columns are those of the result, for any max_text_length", {
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = 0, failure_reason = NA))
    },
    .package = "llmsim"
  )
  d <- labelled_design()
  cols <- c("system_prompt", "style", "ex", "amount", "note", "model")
  for (mtl in c(0, 20, 50)) {
    res <- llmsim::llm_simulation(d, iterations = 1, verbose = FALSE,
                                  max_text_length = mtl,
                                  response_schema = ellmer::type_object(rating = ellmer::type_integer()))
    e <- expand_design(d, labels = TRUE, max_text_length = mtl)
    rows <- match(res$data$condition_id, e$condition_id)
    for (col in cols) {
      expect_identical(e[[col]][rows], res$data[[col]], info = paste(col, mtl))
    }
  }
})

test_that("write_design_csv writes the labels with labels = TRUE", {
  path <- withr::local_tempfile(fileext = ".csv")
  write_design_csv(labelled_design(), path, include_prompts = FALSE, labels = TRUE)
  csv <- utils::read.csv(path)
  expect_setequal(csv$ex, c("none", "long"))
  expect_setequal(csv$system_prompt, c("neutral", "expert"))
})

test_that("labels and max_text_length are checked", {
  d <- labelled_design()
  expect_error(expand_design(d, labels = "yes"))
  expect_error(expand_design(d, labels = TRUE, max_text_length = -1))
})
