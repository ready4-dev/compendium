# Return the First Matching Column Name Present in a Table

Return the First Matching Column Name Present in a Table

## Usage

``` r
get_first_col_chr(tb, candidates_chr, default_1L = NA_character_)
```

## Arguments

- tb:

  Data frame or tibble.

- candidates_chr:

  Character vector of candidate column names in priority order.

- default_1L:

  Scalar fallback returned if no candidate exists (default
  `NA_character_`).

## Value

Scalar character string naming the first matching column or
`default_1L`.
