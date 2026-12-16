# Truncate Cost Text Before Trailing Terminator Patterns

Truncate Cost Text Before Trailing Terminator Patterns

## Usage

``` r
get_clean_cost_text(text_chr, cost_terminator_patterns_chr)
```

## Arguments

- text_chr:

  Scalar cost text string.

- cost_terminator_patterns_chr:

  Character vector of fixed terminator substrings marking the end of the
  cost clause.

## Value

Squished scalar character string truncated before the earliest
terminator match.
