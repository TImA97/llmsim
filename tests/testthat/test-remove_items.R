# --- remove_items / strip_items tests ---
#
# Tests for redacting the verbatim item text from a sim_result
# while keeping the integer item_id index intact. Covers the post-hoc
# remove_items() helper, the combine/analysis interplay (n_items bookkeeping,
# ._assert_identical_item_sets), and the join_criterion(by/items) escape hatch.

make_strip_sim <- function(items, model = "m1") {
  n <- length(items)
  df <- data.frame(
    model = rep(model, n),
    item_id = seq_len(n),
    iteration = rep(1, n),
    system_prompt = "test",
    temperature = 0.7,
    condition_id = rep(1, n),
    number_of_retries = 0,
    seed = 42L
  )
  df$rating <- seq_len(n) %% 5 + 1
  structure(
    list(
      data = df,
      metadata = list(
        call = quote(llm_simulation()),
        call_args = list(items = items, iterations = 1),
        call_args_hash = "abc123",
        condition_grid = data.frame(model = model, condition_id = 1L),
        seeds = seq_len(n) + 100L,
        start_time = as.POSIXct("2025-01-01 10:00:00", tz = "UTC"),
        end_time = as.POSIXct("2025-01-01 10:05:00", tz = "UTC"),
        total_seconds = 300,
        package_version = "0.0.1",
        r_version = R.version.string,
        session_info = as.list(utils::sessionInfo()),
        factor_labels = list(),
        factor_mappings = list()
      )
    ),
    class = "sim_result"
  )
}

## --- remove_items() core behavior ---

test_that("remove_items redacts items but records the count", {
  sim <- make_strip_sim(c("Apple", "Banana", "Cherry"))
  stripped <- remove_items(sim)

  expect_null(stripped$metadata$call_args$items)
  # Key is retained (so length(call_args) and structure are stable)
  expect_true("items" %in% names(stripped$metadata$call_args))
  # Item count is preserved for display / verification
  expect_equal(stripped$metadata$n_items, 3L)
})

test_that("remove_items leaves the data's item_id untouched", {
  sim <- make_strip_sim(c("Apple", "Banana", "Cherry"))
  stripped <- remove_items(sim)
  expect_equal(stripped$data$item_id, 1:3)
})

test_that("remove_items does not modify the input in place", {
  sim <- make_strip_sim(c("Apple", "Banana"))
  before <- sim$metadata$call_args$items
  remove_items(sim)
  expect_equal(sim$metadata$call_args$items, before)
})

test_that("remove_items is idempotent", {
  sim <- make_strip_sim(c("Apple", "Banana", "Cherry"))
  once <- remove_items(sim)
  twice <- remove_items(once)
  expect_null(twice$metadata$call_args$items)
  expect_equal(twice$metadata$n_items, once$metadata$n_items)
})

test_that("remove_items errors on non-sim_result input", {
  expect_error(remove_items(list(a = 1)), "sim_result")
})

## --- print / summary on stripped results ---

test_that("print and summary work on a stripped result", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  expect_output(print(stripped), "Items *: +3")
  expect_output(summary(stripped), "Summary of simulation")
})

test_that("print shows the recorded item count, not 0, for stripped results", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  out <- paste(capture.output(print(stripped)), collapse = "\n")
  # The true count (3) must be reported; length(NULL) would misleadingly give 0
  expect_true(grepl("3", out))
})

## --- join_criterion with a stripped result ---

test_that("join_criterion by = 'item_id' works on a stripped result", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  crit <- data.frame(item_id = 1:3, gold = c(4.2, 3.1, 2.0), stringsAsFactors = FALSE)
  joined <- join_criterion(stripped, crit, key_col = "item_id", by = "item_id")
  expect_true("gold" %in% names(joined$data))
  # item_text must not be reintroduced
  expect_false("item_text" %in% names(joined$data))
})

test_that("join_criterion by = 'item_text' with items override works on stripped", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  crit <- data.frame(fruit = c("Apple", "Banana", "Cherry"), gold = c(4.2, 3.1, 2.0),
                     stringsAsFactors = FALSE)
  joined <- join_criterion(stripped, crit, key_col = "fruit", by = "item_text",
                           items = c("Apple", "Banana", "Cherry"))
  expect_true("gold" %in% names(joined$data))
})

test_that("join_criterion by = 'item_text' without items errors clearly on stripped", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  crit <- data.frame(fruit = c("Apple", "Banana", "Cherry"), gold = c(4.2, 3.1, 2.0),
                     stringsAsFactors = FALSE)
  expect_error(
    join_criterion(stripped, crit, key_col = "fruit", by = "item_text"),
    "item text"
  )
})

test_that("join_criterion default (item_text) still works on a non-stripped result", {
  sim <- make_strip_sim(c("Apple", "Banana", "Cherry"))
  crit <- data.frame(fruit = c("Apple", "Banana", "Cherry"), gold = c(4.2, 3.1, 2.0),
                     stringsAsFactors = FALSE)
  joined <- join_criterion(sim, crit, key_col = "fruit")
  expect_true("gold" %in% names(joined$data))
})

test_that("join_criterion rejects an invalid by value", {
  sim <- make_strip_sim(c("Apple", "Banana"))
  crit <- data.frame(x = 1:2, gold = 1:2, stringsAsFactors = FALSE)
  expect_error(join_criterion(sim, crit, key_col = "x", by = "bogus"), "by must be")
})

## --- combine_simulations n_items bookkeeping ---

test_that("combine_simulations carries n_items through for stripped runs", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- remove_items(make_strip_sim(c("X", "Y", "Z"), model = "m2"))
  combined <- combine_simulations(a, b, names = c("A", "B"))

  expect_length(combined$metadata$n_items, 2)
  expect_equal(unlist(combined$metadata$n_items), c(3L, 3L))
})

test_that("combine_simulations records differing counts for stripped runs", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- remove_items(make_strip_sim(c("X", "Y"), model = "m2"))
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_equal(unlist(combined$metadata$n_items), c(3L, 2L))
})

## --- ._assert_identical_item_sets drives boot_means ---

test_that("boot_means runs when all runs are stripped with equal item counts", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- remove_items(make_strip_sim(c("X", "Y", "Z"), model = "m2"))
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_silent(boot_means(combined, llm_col = "rating", repetitions = 10, seed = 1))
})

test_that("boot_means errors when stripped runs have different item counts", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- remove_items(make_strip_sim(c("X", "Y"), model = "m2"))
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_error(
    boot_means(combined, llm_col = "rating", repetitions = 10, seed = 1),
    "different item counts"
  )
})

test_that("boot_means errors when some runs are stripped and others are not", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m2")
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_error(
    boot_means(combined, llm_col = "rating", repetitions = 10, seed = 1),
    "stripped"
  )
})

test_that("boot_means still runs on a combined non-stripped result with identical items", {
  a <- make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1")
  b <- make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m2")
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_silent(boot_means(combined, llm_col = "rating", repetitions = 10, seed = 1))
})

## --- ._fmt_n_items display helper ---

test_that("._fmt_n_items reports count, stripped label, or NA gracefully", {
  # Single-run result with items
  with_items <- make_strip_sim(c("Apple", "Banana"))
  expect_equal(llmsim:::._fmt_n_items(with_items$metadata), "2")

  # Single-run result stripped
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana")))
  expect_equal(llmsim:::._fmt_n_items(stripped$metadata), "2")

  # No items and no recorded count -> "(stripped)"
  bare <- with_items$metadata
  bare$call_args$items <- NULL
  expect_equal(llmsim:::._fmt_n_items(bare), "(stripped)")
})

## --- workflows on stripped results ---

response_schema_strip <- ellmer::type_object(
  rating = ellmer::type_integer("Rating")
)

# Mock dispatch + chat handle around a call that returns a sim_result
with_mock_dispatch <- function(sim_call) {
  dispatch_fn <- function(chat_handle, prompt, response_schema) {
    list(
      parsed = list(rating = 4L),
      metadata = list(
        duration_ms = 50,
        tokens_in = 20L,
        tokens_out = 8L,
        cost_usd = 0.0005,
        failure_reason = NA
      )
    )
  }
  orig_dispatch <- llmsim:::._dispatch_llm
  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._dispatch_llm", dispatch_fn, ns = "llmsim")
  assignInNamespace("._create_chat_handle",
                    function(provider, model, host_url, system_prompt, seed,
                             ellmer_params = NULL, ...) function(messages) NULL,
                    ns = "llmsim")
  withr::defer(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"))
  withr::defer(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"))
  force(sim_call)
}

# Run a real (mocked) llm_simulation with a given strip_items setting
run_strip_sim <- function(items, strip_items = TRUE) {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = items,
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater."
  )
  with_mock_dispatch({
    llmsim::llm_simulation(
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema_strip,
      strip_items = strip_items,
      verbose = FALSE
    )
  })
}

## --- replicate_simulation on stripped results ---

test_that("replicate_simulation errors informatively on a stripped result", {
  stripped <- run_strip_sim(c("A", "B"), strip_items = TRUE)
  expect_null(stripped$metadata$call_args$items)

  expect_error(
    llmsim::replicate_simulation(stripped, iterations = 2),
    "redacted"
  )
})

test_that("replicate_simulation accepts items for a stripped result", {
  stripped <- run_strip_sim(c("A", "B"), strip_items = TRUE)

  reprod <- with_mock_dispatch({
    llmsim::replicate_simulation(
      stripped,
      iterations = 2,
      items = c("A", "B"),
      verbose = FALSE
    )
  })

  expect_s3_class(reprod, "sim_result")
  # 2 items x 1 model x 2 iterations
  expect_equal(nrow(reprod$data), 4L)
  # The replicate of a redacted result stays redacted
  expect_null(reprod$metadata$call_args$items)
  expect_equal(reprod$metadata$n_items, 2L)
})

## --- strip_items persisted across checkpoint resume ---

# Build a mock checkpoint (1 of 2 calls completed) with a given call_args
make_strip_checkpoint <- function(call_args, tmp_dir) {
  ckpt <- list(
    results = data.frame(
      model = "m1",
      system_prompt = "You are a rater.",
      item_id = 1L,
      iteration = 1L,
      temperature = 0.7,
      condition_id = 1L,
      number_of_retries = 0L,
      iteration_start_time = as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
      duration_ms = 50L,
      tokens_in = 20L,
      tokens_out = 8L,
      cost_usd = 0.0005,
      failure_reason = NA,
      seed = 100L,
      rating = 4L,
      stringsAsFactors = FALSE
    ),
    seed_array = c(100L, 200L),
    seed_idx = 2,
    call_args_hash = llmsim:::._hash_call_args(call_args),
    call_args = call_args
  )
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))
}

base_strip_call_args <- function(strip_items = TRUE) {
  call_args <- list(
    prompt = "Rate {{item}}.",
    items = c("A", "B"),
    factors = list(),
    models = "m1",
    provider = "ollama",
    host_url = "http://localhost:11434",
    system_prompt = "You are a rater.",
    iterations = 1,
    response_schema = response_schema_strip,
    seeds = NULL,
    max_text_length = 20,
    max_retries = 3,
    backoff_base = 30,
    backoff_max = 60,
    ellmer_params = NULL,
    delay = 0,
    track_energy = "auto"
  )
  if (strip_items) {
    call_args$strip_items <- TRUE
  }
  call_args
}

test_that("continue_simulation keeps the redaction stored in the checkpoint", {
  tmp_dir <- tempfile("ckpt_strip_keep")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  make_strip_checkpoint(base_strip_call_args(strip_items = TRUE), tmp_dir)

  result <- with_mock_dispatch({
    llmsim::continue_simulation(
      tmp_dir,
      verbose = FALSE,
      checkpoint = checkpoint_options(cleanup = FALSE))
  })

  expect_equal(nrow(result$data), 2L)
  # Redaction must be preserved in the resumed result
  expect_null(result$metadata$call_args$items)
  expect_equal(result$metadata$n_items, 2L)
  # And the setting persists in the stored call arguments
  expect_true(isTRUE(result$metadata$call_args$strip_items))
  # The do.call() resume embeds the design object in the captured call:
  # the strip must sanitize it
  expect_identical(result$metadata$call$design, quote(design))
})

test_that("continue_simulation strip_items = FALSE override restores items", {
  tmp_dir <- tempfile("ckpt_strip_off")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  make_strip_checkpoint(base_strip_call_args(strip_items = TRUE), tmp_dir)

  result <- with_mock_dispatch({
    llmsim::continue_simulation(
      tmp_dir,
      verbose = FALSE,
      strip_items = FALSE,
      checkpoint = checkpoint_options(cleanup = FALSE)
    )
  })

  expect_equal(result$metadata$call_args$items, c("A", "B"))
})

test_that("continue_simulation on a checkpoint without strip_items keeps items", {
  # A checkpoint whose call arguments have no strip_items field: the resume
  # must inherit FALSE and keep the items.
  tmp_dir <- tempfile("ckpt_strip_missing")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  make_strip_checkpoint(base_strip_call_args(strip_items = FALSE), tmp_dir)

  result <- with_mock_dispatch({
    llmsim::continue_simulation(
      tmp_dir,
      verbose = FALSE,
      checkpoint = checkpoint_options(cleanup = FALSE))
  })

  expect_equal(result$metadata$call_args$items, c("A", "B"))
  expect_false(isTRUE(result$metadata$call_args$strip_items))
})

## --- extend_simulation on a stripped base ---

test_that("extend_simulation errors informatively on a stripped base", {
  stripped <- run_strip_sim(c("A", "B"), strip_items = TRUE)

  expect_error(
    llmsim::extend_simulation(stripped, iterations = 1, verbose = FALSE),
    "redacted"
  )
})

test_that("extend_simulation on a stripped base inherits the redaction", {
  stripped <- run_strip_sim(c("A", "B"), strip_items = TRUE)

  extended <- with_mock_dispatch({
    llmsim::extend_simulation(
      stripped,
      items = c("A", "B"),
      iterations = 1,
      verbose = FALSE
    )
  })

  expect_s3_class(extended, "sim_result")
  # Both runs stripped: base untouched, extended run inherited the strip
  expect_null(extended$metadata$call_args[[1]]$items)
  expect_null(extended$metadata$call_args[[2]]$items)
  # The combined result is item-level analyzable (both stripped, same counts)
  expect_silent(
    llmsim::boot_means(extended, llm_col = "rating", repetitions = 5, seed = 1)
  )
})

## --- metadata$call can embed item text — sanitize it on strip ---

test_that("strip_items sanitizes an inline design captured in metadata$call", {
  # match.call() captures a literally-typed inline create_design(...) including
  # the item text; the strip must remove it from the stored call.
  res <- with_mock_dispatch({
    llmsim::llm_simulation(
      create_design(prompt = "Rate {{item}}.",
                    items = c("SECRETITEM", "Alpha"),
                    factors = list(), models = "m1", system_prompt = "s"),
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema_strip,
      strip_items = TRUE,
      verbose = FALSE
    )
  })

  expect_null(res$metadata$call_args$items)
  call_txt <- paste(deparse(res$metadata$call), collapse = " ")
  expect_false(grepl("SECRETITEM", call_txt, fixed = TRUE))
  # design argument replaced by a bare symbol
  expect_identical(res$metadata$call$design, quote(design))
})

test_that("remove_items sanitizes an embedded design in metadata$call", {
  res <- with_mock_dispatch({
    llmsim::llm_simulation(
      create_design(prompt = "Rate {{item}}.",
                    items = c("SECRETITEM", "Alpha"),
                    factors = list(), models = "m1", system_prompt = "s"),
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema_strip,
      strip_items = FALSE,
      verbose = FALSE
    )
  })

  # Pre-condition: the inline capture embeds the item text
  expect_true(grepl("SECRETITEM", paste(deparse(res$metadata$call), collapse = " "),
                    fixed = TRUE))

  stripped <- remove_items(res)
  expect_false(grepl("SECRETITEM", paste(deparse(stripped$metadata$call), collapse = " "),
                     fixed = TRUE))
  expect_identical(stripped$metadata$call$design, quote(design))
  # Still a call object: combine_simulations() flattening stays compatible
  expect_true(is.call(stripped$metadata$call))
})

## --- archive_simulation warns on redacted items ---

test_that("archive_simulation warns on a stripped result", {
  # Live (mock-dispatched) results so the call_args are complete
  stripped <- remove_items(run_strip_sim(c("A", "B"), strip_items = FALSE))
  tar_path <- file.path(tempfile("repro_strip_"), "stripped.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))

  expect_warning(llmsim::archive_simulation(stripped, tar_path), "redacted")
  expect_true(file.exists(tar_path))

  # No redaction warning for an unstripped result
  plain <- run_strip_sim(c("A", "B"), strip_items = FALSE)
  expect_no_warning(llmsim::archive_simulation(plain, tar_path))
})

test_that("archive_simulation warns per redacted run on a combined result", {
  a <- run_strip_sim(c("A", "B"), strip_items = TRUE)
  b <- run_strip_sim(c("A", "B"), strip_items = FALSE)
  combined <- combine_simulations(a, b, names = c("A", "B"))

  tar_path <- file.path(tempfile("repro_comb_"), "combined.tar.gz")
  dir.create(dirname(tar_path), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(tar_path), recursive = TRUE))

  expect_warning(llmsim::archive_simulation(combined, tar_path), "1 of 2")

  # Fully stripped combined: both runs counted
  both <- combine_simulations(a, remove_items(b), names = c("A", "B"))
  expect_warning(llmsim::archive_simulation(both, tar_path), "2 of 2")
})

test_that("answers quoted in failure_reason are removed with the items", {
  res <- example_sim
  res$data$failure_reason[1:2] <- c(
    "Field 'rating': could not convert 'I rate the gift card high' to integer",
    "Field 'label': 'gift card' is not one of the allowed values (a, b)")
  stripped <- llmsim::remove_items(res)
  expect_equal(stripped$data$failure_reason[1:2], c(
    "Field 'rating': could not convert (answer removed) to integer",
    "Field 'label': (answer removed) is not one of the allowed values (a, b)"))
  # Other reasons are kept
  expect_equal(stripped$data$failure_reason[-(1:2)], res$data$failure_reason[-(1:2)])
})
