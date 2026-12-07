# Creates the example data shipped with llmsim: `example_sim` (the result
# of the run shown in the getting-started vignette) and `example_criterion`
# (made-up criterion values for its items), saved to data/.
#
# The design and the llm_simulation() call must stay identical to the
# getting-started vignette, the setup of the advanced-features vignette and
# the README example workflow. Rerun this script when that code changes or
# when the structure of a sim_result changes (new result columns or
# metadata fields), so the shipped data matches the package.
#
# Requirements: the installed llmsim version to be documented, and a local
# Ollama server with gemma3:4b, gemma3:12b and llama3.1:8b. The run makes
# 4,800 calls (about 30 minutes on the machine used for the first run).
# Run from the package root, so that usethis::use_data() finds data/.

library(llmsim)
library(ellmer)

items <- c(
  "hit rock bottom",
  "bite the bullet",
  "break the ice",
  "spill the beans",
  "let the cat out of the bag",
  "on the fence",
  "once in a blue moon",
  "kick the bucket",
  "beat around the bush",
  "cut corners",
  "in a nutshell",
  "sooner or later",
  "pros and cons",
  "wild goose chase",
  "the ball is in your court",
  "throw in the towel",
  "a blessing in disguise",
  "better late than never",
  "piece of cake",
  "under the weather"
)

# paste0() joins the pieces without a separator: each piece ends with its own
# space, and so do the non-empty example levels, so the empty level leaves
# no double space
prompt <- paste0(
  "Could you please rate how reading the following multi-word expression makes a person feel. ",
  "Use a scale from 1 to 9, where 1 means very negative, bad and 9 means very positive, good. ",
  "{{example}}",
  "The expression is: {{item}}. ",
  "Only answer a number from 1 to 9. Please limit your answer to numbers."
)

factors <- list(
  example = c(
    no_example = "",
    lower_anchor = "Examples of words that would get a rating of 1 are pedophile, AIDS, and wreck. ",
    upper_anchor = "Examples of words that would get a rating of 9 are vacation, fantastic, and laugh. ",
    both_anchors = "Examples of words that would get a rating of 1 are pedophile, AIDS, and wreck. Examples of words that would get a rating of 9 are vacation, fantastic, and laugh. "
  )
)

design <- create_design(
  prompt = prompt,
  items = items,
  models = c("gemma3:4b", "gemma3:12b", "llama3.1:8b"),
  system_prompt = "",
  factors = factors
)

schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating on a scale of 1 to 9")
)

# run LLM simulation (fixed seed, so the drawn call seeds can be recreated)
set.seed(2026)
example_sim <- llm_simulation(
  design = design,
  iterations = 20,
  provider = "ollama",
  host_url = "http://localhost:11434",
  response_schema = schema,
  value_range = list(rating = c(1, 9)),
  ellmer_params = list(temperature = 1),
  max_text_length = 20,
  call_order = "grid",
  checkpoint = checkpoint_options(dir = "checkpoints/getting-started")
)

# clean data
cl <- example_sim$metadata$call
if (is.list(cl)) {
  cl <- lapply(cl, function(cc) { cc$checkpoint$dir <- "<not stored>"; cc })
} else {
  cl$checkpoint$dir <- "<not stored>"
}
example_sim$metadata$call <- cl

# keep the sessionInfo structure (archive_simulation() and print.sessionInfo() need it),
# but drop the machine-specific paths inside it
si <- example_sim$metadata$session_info
# the path of each package's DESCRIPTION is stored as attribute "file"
strip_paths <- function(p) { attr(p, "file") <- NULL; p$LibPath <- NULL; p }
si$otherPkgs  <- lapply(si$otherPkgs, strip_paths)
si$loadedOnly <- lapply(si$loadedOnly, strip_paths)
example_sim$metadata$session_info <- si

# final privacy check: must be all FALSE
d <- deparse(example_sim)
stopifnot(
  !any(grepl("/home/", d, fixed = TRUE)),
  !any(grepl("sk-", d, fixed = TRUE))
)

# define some (arbitrary criterion data)
example_criterion <- data.frame(
  item_text = items,
  gold_rating = c(
    1.5, 3.5, 7.0, 5.0, 4.5, 4.5, 5.0, 1.5, 3.0, 3.0,
    6.5, 5.0, 5.5, 3.0, 5.5, 2.5, 7.0, 6.0, 7.0, 2.5
  ),
  stringsAsFactors = FALSE
)

# save data for R package
usethis::use_data(example_sim, example_criterion, compress = "xz", overwrite = TRUE)

