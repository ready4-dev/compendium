# Validate Cross-Sheet Row Alignment Between Summary and Extended Workbooks

Detects accidental Excel partial-column sorts or row shifts by comparing
author surnames, publication years, pricing years, and TF-IDF content
similarity across `Paper_id` joins between `summary_tb` and
`extended_tb`.

## Usage

``` r
validate_cross_sheet_alignment(
  summary_tb,
  extended_tb,
  schema_report_tb = NULL,
  stop_on_severe_shift_lgl = TRUE,
  min_other_score_dbl = 10,
  min_score_margin_dbl = 6,
  severe_min_n_int = 4L,
  severe_min_prop_dbl = 0.25
)
```

## Arguments

- summary_tb:

  Summary input tibble.

- extended_tb:

  Extended input tibble.

- schema_report_tb:

  Optional schema report tibble from
  [`validate_input_schema()`](https://ready4-dev.github.io/compendium/reference/validate_input_schema.md).

- stop_on_severe_shift_lgl:

  Logical scalar; if `TRUE`, halts execution when severe cross-sheet
  misalignment is detected.

- min_other_score_dbl:

  Minimum TF-IDF score against another paper to flag misalignment.

- min_score_margin_dbl:

  Minimum score margin over self-match to flag misalignment.

- severe_min_n_int:

  Minimum misaligned paper count for a `"SEVERE_SHIFT"` status.

- severe_min_prop_dbl:

  Minimum misaligned paper proportion for `"SEVERE_SHIFT"`.

## Value

A list with `report_rows_tb` (summary audit rows) and `detail_tb`
(per-paper diagnostics).
