# Remove a Trailing Parenthetical Time Horizon Suffix From a Result Segment

Remove a Trailing Parenthetical Time Horizon Suffix From a Result
Segment

## Usage

``` r
get_without_horizon_suffix(text_chr, horizon_chr)
```

## Arguments

- text_chr:

  Scalar result string.

- horizon_chr:

  Scalar horizon string inside trailing parentheses.

## Value

Scalar character string with `"(<horizon_chr>)"` removed.
