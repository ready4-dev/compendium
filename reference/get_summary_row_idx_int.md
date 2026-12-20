# Get summary-sheet row indices from Sheet Row display labels

Extracts the integer row index `N` from labels such as `"Row 36 (#95)"`.

## Usage

``` r
get_summary_row_idx_int(x)
```

## Arguments

- x:

  Character vector of `Sheet Row` display labels.

## Value

Integer vector of the same length as `x`, with `NA_integer_` where no
`"Row <digits>"` token is present.
