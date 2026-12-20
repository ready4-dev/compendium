# Make a classified watchlist from summary-sheet note, scope, and validity columns

Make a classified watchlist from summary-sheet note, scope, and validity
columns

## Usage

``` r
make_manuscript_summary_notes_ls(summary_tb, note_cols_chr = NULL)
```

## Arguments

- summary_tb:

  A tibble or data frame containing the reviewer `summary` sheet.

- note_cols_chr:

  Optional character vector of explicit column names to scan
  (auto-detected if `NULL`).

## Value

A named list with `notes_tb` (a tibble), `notes_summary_tb` (a tibble),
and `validity_summary_1L_chr` (a length-1 character vector).
