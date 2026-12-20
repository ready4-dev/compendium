# Get a character column safely from a tibble, returning fallback if absent

Get a character column safely from a tibble, returning fallback if
absent

## Usage

``` r
get_safe_col_chr(tb, col_1L_chr, default_1L_chr = NA_character_)
```

## Arguments

- tb:

  Tibble or data frame.

- col_1L_chr:

  Column name.

- default_1L_chr:

  Fallback scalar when column is absent.

## Value

Character vector of length `nrow(tb)`.
