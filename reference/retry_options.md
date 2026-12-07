# Settings for retrying failed calls

Creates the settings for the `retry` argument of
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md):
how often a failed call is tried again and how long to wait in between.

## Usage

``` r
retry_options(max_retries = 3, backoff_base = 5, backoff_max = 60)
```

## Arguments

- max_retries:

  How often a failed call is tried again: a whole number of 0 or more.
  Default `3`; `0` means no second try.

- backoff_base:

  How long to wait before the first retry, in seconds: a number of 0 or
  more. Default `5`.

- backoff_max:

  The longest wait between two retries, in seconds: a number of 0 or
  more. Default `60`. Longer waits are shortened to this value.

## Value

A `retry_options` object (a list with `max_retries`, `backoff_base` and
`backoff_max`).

## Details

Only temporary problems are retried: too many requests (rate limits,
HTTP status 429, except an account without credit, see below), timeouts,
server errors (status 5xx), overloaded servers and failed connections.
Other errors, such as a wrong API key, an unknown model name or an
invalid request, fail at once, because trying again would not help.

An account without credit is not retried either: HTTP status 402, or
status 429 with the error code `insufficient_quota` (how OpenAI reports
an empty account; a plain 429 is a rate limit). It stops the run, see
[`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).

A call that still fails after all retries is kept as a row with its
error in `failure_reason`. The column `number_of_retries` shows how many
retries each call needed.

Each further retry waits twice as long as the one before ("exponential
backoff"), so the defaults wait 5, 10 and 20 seconds. The waiting gives
an overloaded or rate-limited server time to recover.

## See also

[`checkpoint_options()`](https://tima97.github.io/llmsim/reference/checkpoint_options.md)
for saving progress.

## Examples

``` r
retry_options()
#> Retry settings
#>   Retries:  3
#>   Wait:     5 s, doubling, at most 60 s

# More retries with shorter waits, e.g. for a busy local server
retry_options(max_retries = 5, backoff_base = 1, backoff_max = 30)
#> Retry settings
#>   Retries:  5
#>   Wait:     1 s, doubling, at most 30 s
```
