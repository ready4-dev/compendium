# Deduplicate and Sort Pattern Vectors Longest-First Within a Named List

Ensures greedy regex alternation matches longer multi-word phrases
before shorter substrings.

## Usage

``` r
update_to_normalized_list(patterns_ls)
```

## Arguments

- patterns_ls:

  Named list of character pattern vectors.

## Value

Named list with each vector deduplicated and ordered by decreasing
[`nchar()`](https://rdrr.io/r/base/nchar.html).
