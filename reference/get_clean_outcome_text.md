# Truncate Outcome Text Before Trailing Terminator Patterns

Truncate Outcome Text Before Trailing Terminator Patterns

## Usage

``` r
get_clean_outcome_text(text_chr, outcome_terminator_patterns_chr)
```

## Arguments

- text_chr:

  Scalar outcome text string.

- outcome_terminator_patterns_chr:

  Character vector of fixed terminator substrings marking the end of the
  outcome clause.

## Value

Squished scalar character string with leading colons removed and
truncated before the earliest terminator match.
