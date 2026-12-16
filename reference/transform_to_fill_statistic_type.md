# Backfill Missing `Statistic_Type` From Pre-Item Header Text

Backfill Missing `Statistic_Type` From Pre-Item Header Text

## Usage

``` r
transform_to_fill_statistic_type(
  .data,
  statistic_col = "Statistic_Type",
  source_col = CE_Pre_Item_Text
)
```

## Arguments

- .data:

  Data frame or tibble.

- statistic_col:

  Output column name for statistic type.

- source_col:

  Unquoted column name containing header text (default
  `CE_Pre_Item_Text`).

## Value

`.data` with missing `statistic_col` entries inferred (`"ICER"`,
`"ROI"`, `"INMB"`, `"NMB"`).
