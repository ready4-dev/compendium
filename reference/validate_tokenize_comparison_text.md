# Tokenize Text Into Meaningful Alpha/Numeric Comparison Terms

Tokenize Text Into Meaningful Alpha/Numeric Comparison Terms

## Usage

``` r
validate_tokenize_comparison_text(
  text_1L,
  include_numbers_lgl = TRUE,
  stop_words_chr = character()
)
```

## Arguments

- text_1L:

  Scalar character string to tokenize.

- include_numbers_lgl:

  Logical scalar; if `TRUE`, extracts multi-digit numbers.

- stop_words_chr:

  Character vector of domain stop-words to exclude.

## Value

Character vector of unique lowercase tokens.
