# llmsim

Run LLM-based simulation studies. Supply a prompt template with `{{placeholder}}` markers, a set of stimuli items, and a list of experimental factors — the package crosses all dimensions (models × conditions × items × iterations) and collects structured ratings from any LLM backend via `ellmer`.

## Quick start

```r
devtools::load_all()

llm_simulation(
  prompt = "Rate how this makes a person feel on a 0-100 scale: {{item}}",
  items  = c("happy day", "dark cloud", "bright smile"),
  factors = list(example = c("", "Examples of a 100 are vacation and laugh.")),
  models  = c("llama3.1", "gemma3:12b"),
  provider = "ollama",
  host_url = "http://localhost:11434",
  system_prompt = "You are a helpful assistant.",
  n_iter = 3
)
```

## Currently supported

- Multiple LLM backends via `ellmer` (Ollama, OpenAI, Anthropic, LM Studio)
- Prompt templates from inline strings or `.md`/`.txt` files
- Arbitrary experimental factors crossed into a condition grid
- Custom response schemas through `ellmer::type_object()`
- Per-call seed tracking for reproducibility