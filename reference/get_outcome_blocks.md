# Extract Primary Outcome Type and Cleaned Outcome Text Block

Extract Primary Outcome Type and Cleaned Outcome Text Block

## Usage

``` r
get_outcome_blocks(
  text_chr,
  outcome_patterns_ls,
  outcome_terminator_patterns_chr,
  keep_unmatched_rows_lgl = TRUE
)
```

## Arguments

- text_chr:

  Scalar result string.

- outcome_patterns_ls:

  Named list mapping outcome types to fixed substring patterns.

- outcome_terminator_patterns_chr:

  Character vector of terminator substrings passed to
  [`get_clean_outcome_text()`](https://ready4-dev.github.io/compendium/reference/get_clean_outcome_text.md).

- keep_unmatched_rows_lgl:

  Logical scalar; if `TRUE`, returns the full squished text under
  `Outcome_Type = NA_character_` when no anchor matches.

## Value

Tibble with columns `Outcome_Type` and `Outcome_Text`.
