# Remove a Leading Time Horizon Prefix From a Result Segment

Remove a Leading Time Horizon Prefix From a Result Segment

## Usage

``` r
get_without_horizon_prefix(text_chr, horizon_chr)
```

## Arguments

- text_chr:

  Scalar result string.

- horizon_chr:

  Scalar horizon string to strip from the start.

## Value

Scalar character string with `"<horizon_chr>:"` removed.
