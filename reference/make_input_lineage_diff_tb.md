# Diff two workbook snapshots for Report 1 (Input Lineage)

Diff two workbook snapshots for Report 1 (Input Lineage)

## Usage

``` r
make_input_lineage_diff_tb(
  prev_path_1L_chr,
  curr_path_1L_chr,
  prev_sheet_1L_chr = 1L,
  curr_sheet_1L_chr = prev_sheet_1L_chr,
  key_cols_chr = c("Paper_id", "Final_Intervention", "Final_Comparator", "Perspective",
    "Outcome_Measure")
)
```

## Arguments

- prev_path_1L_chr:

  Path to earlier or author-side Excel snapshot.

- curr_path_1L_chr:

  Path to current compendium Excel workbook.

- prev_sheet_1L_chr:

  Sheet name or 1-based index for prev_path_1L_chr.

- curr_sheet_1L_chr:

  Sheet name or 1-based index for curr_path_1L_chr.

- key_cols_chr:

  Columns used to align records across snapshots.

## Value

Tibble flagging Added, Dropped, Modified_Field, and Unchanged rows.
