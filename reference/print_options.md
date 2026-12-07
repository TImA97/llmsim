# Print checkpoint or retry settings

Print checkpoint or retry settings

## Usage

``` r
# S3 method for class 'checkpoint_options'
print(x, ...)

# S3 method for class 'retry_options'
print(x, ...)
```

## Arguments

- x:

  A `checkpoint_options` or `retry_options` object.

- ...:

  Not used.

## Value

`x`, invisibly.

## Examples

``` r
print(checkpoint_options(dir = "checkpoints/study1"))
#> Checkpoint settings
#>   Folder:   checkpoints/study1
#>   Interval: every 50 calls
#>   Cleanup:  delete after a successful run
print(retry_options())
#> Retry settings
#>   Retries:  3
#>   Wait:     5 s, doubling, at most 60 s
```
