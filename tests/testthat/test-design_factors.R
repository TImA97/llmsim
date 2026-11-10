# Design columns (model, system_prompt, design factors) as factors in the
# order of the design, and slimming of long system prompts.

df_schema <- ellmer::type_object(rating = ellmer::type_integer("Rating"))

df_meta <- list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                cost_usd = 0, failure_reason = NA)

local_df_dispatch <- function(env = parent.frame()) {
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L), metadata = df_meta)
    },
    .package = "llmsim",
    .env = env
  )
}

df_design <- function(models = c("zeta", "alpha"),
                      system_prompt = "",
                      factors = list(style = c("z_formal", "a_casual"),
                                     scale = c(9, 5))) {
  llmsim::create_design(
    prompt = "Rate {{item}} {{style}} {{scale}}.",
    items = c("one", "two"),
    models = models,
    system_prompt = system_prompt,
    factors = factors
  )
}

df_run <- function(design, ...) {
  llmsim::llm_simulation(design, iterations = 1, verbose = FALSE,
                         response_schema = df_schema, ...)
}

test_that("design columns are factors in the order of the design", {
  local_df_dispatch()
  res <- df_run(df_design())
  expect_s3_class(res$data$model, "factor")
  expect_equal(levels(res$data$model), c("zeta", "alpha"))
  expect_s3_class(res$data$style, "factor")
  expect_equal(levels(res$data$style), c("z_formal", "a_casual"))
  expect_s3_class(res$data$system_prompt, "factor")
  expect_equal(levels(res$data$system_prompt), "")
  # all levels numbers: stays numeric
  expect_true(is.numeric(res$data$scale))
  # other columns keep their type
  expect_true(is.numeric(res$data$iteration))
  expect_true(is.integer(res$data$item_id))
})

test_that("mixed and logical levels become factors; slimmed factors use labels", {
  local_df_dispatch()
  d <- llmsim::create_design(
    prompt = "Rate {{item}} {{mix}} {{flag}} {{ex}}.",
    items = c("one", "two"), models = "m", system_prompt = "",
    factors = list(mix = c("none", 5, 7), flag = c(TRUE, FALSE),
                   ex = c(short = "", long = strrep("Example text. ", 5)))
  )
  res <- df_run(d)
  expect_equal(levels(res$data$mix), c("none", "5", "7"))
  expect_s3_class(res$data$flag, "factor")
  expect_equal(levels(res$data$ex), c("short", "long"))
})

test_that("tables of the analysis functions follow the design order", {
  local_df_dispatch()
  res <- df_run(df_design())
  expect_equal(as.character(llmsim::missingness_report(res, group_by = "model")$model),
               c("zeta", "alpha"))
  agg <- llmsim::aggregate_simulation(res, group_by = "model")
  expect_equal(as.character(agg$model), c("zeta", "alpha"))
})

test_that("long system prompts are slimmed to labels", {
  local_df_dispatch()
  long_sp <- c(neutral = "", expert = "You are an experienced and careful rater.")
  res <- df_run(df_design(system_prompt = long_sp))
  expect_equal(levels(res$data$system_prompt), c("neutral", "expert"))
  map <- res$metadata$factor_mappings$system_prompt
  expect_equal(map$id, c("neutral", "expert"))
  expect_equal(map$level, unname(long_sp))

  # unnamed: system_prompt_1, system_prompt_2
  res2 <- df_run(df_design(system_prompt = unname(long_sp)))
  expect_equal(levels(res2$data$system_prompt), c("system_prompt_1", "system_prompt_2"))

  # max_text_length = 0 keeps the full texts
  res3 <- df_run(df_design(system_prompt = long_sp), max_text_length = 0)
  expect_equal(levels(res3$data$system_prompt), unname(long_sp))
  expect_null(res3$metadata$factor_mappings$system_prompt)
})

test_that("short system prompts keep their text and add no mapping", {
  local_df_dispatch()
  res <- df_run(df_design(system_prompt = c("", "Be brief.")))
  expect_equal(levels(res$data$system_prompt), c("", "Be brief."))
  expect_null(res$metadata$factor_mappings$system_prompt)
})

test_that("system prompt names must be unique and complete", {
  expect_error(df_design(system_prompt = c(a = "x", a = "y")), "unique and non-empty")
  expect_error(df_design(system_prompt = c(a = "x", "y")), "unique and non-empty")
})

test_that("unnamed system prompts keep their checkpoint hash", {
  d <- df_design()
  ca <- list(prompt = d$metadata$prompt, items = d$metadata$items,
             models = d$metadata$models, system_prompt = d$metadata$system_prompt,
             factors = d$metadata$factors, iterations = 1L)
  ca_plain <- ca
  ca_plain$system_prompt <- ""
  expect_identical(llmsim:::._hash_call_args(ca), llmsim:::._hash_call_args(ca_plain))
})

test_that("a resumed run gives the same factor columns", {
  local_df_dispatch()
  dir <- withr::local_tempdir()
  full <- df_run(df_design(), checkpoint = checkpoint_options(dir = dir, cleanup = FALSE))
  ckpt <- readRDS(file.path(dir, "checkpoint.rds"))
  expect_false(is.factor(ckpt$results$model))   # checkpoints keep text
  ckpt$results <- ckpt$results[1:3, ]
  ckpt$seed_idx <- 4
  saveRDS(ckpt, file.path(dir, "checkpoint.rds"))
  resumed <- suppressMessages(df_run(df_design(), checkpoint = checkpoint_options(dir = dir)))
  expect_identical(levels(resumed$data$model), levels(full$data$model))
  expect_identical(levels(resumed$data$style), levels(full$data$style))
})

test_that("combining merges levels in run order", {
  local_df_dispatch()
  a <- df_run(df_design(models = c("zeta", "alpha")))
  b <- df_run(df_design(models = c("beta", "zeta"),
                        factors = list(style = c("new_style", "z_formal"), scale = c(9, 5))))
  cmb <- llmsim::combine_simulations(a, b)
  expect_equal(levels(cmb$data$model), c("zeta", "alpha", "beta"))
  expect_equal(levels(cmb$data$style), c("z_formal", "a_casual", "new_style"))
  expect_true(is.numeric(cmb$data$scale))

  # an older result with text columns can still be combined
  old <- a
  old$data$model <- as.character(old$data$model)
  old$data$style <- as.character(old$data$style)
  cmb2 <- llmsim::combine_simulations(old, b)
  expect_s3_class(cmb2$data$model, "factor")
  expect_setequal(levels(cmb2$data$model), c("zeta", "alpha", "beta"))
})

test_that("combining runs with slimmed system prompts keeps one label per text", {
  local_df_dispatch()
  sp1 <- c(neutral = "", expert = "You are an experienced and careful rater.")
  sp2 <- c(expert2 = "You are an experienced and careful rater.",
           novice = "You have never rated anything before today.")
  a <- df_run(df_design(system_prompt = sp1))
  b <- df_run(df_design(system_prompt = sp2))
  cmb <- llmsim::combine_simulations(a, b)
  # the same text gets the same label in both runs
  texts <- c(sp1, sp2)
  expect_equal(nlevels(cmb$data$system_prompt), length(unique(texts)))
  expect_s3_class(cmb$data$system_prompt, "factor")
})

test_that("results with text columns still work in the analysis functions", {
  old <- example_sim
  old$data$model <- as.character(old$data$model)
  old$data$example <- as.character(old$data$example)
  joined <- llmsim::join_criterion(old, example_criterion, key_col = "item_text",
                                   add_cols = "gold_rating")
  expect_no_error(llmsim::evaluate_correlations(joined, "rating", "gold_rating"))
  expect_no_error(llmsim::boot_correlations(joined, "rating", "gold_rating",
                                            n_iter = 1, repetitions = 2, seed = 1))
  expect_no_error(utils::capture.output(summary(old)))
})
