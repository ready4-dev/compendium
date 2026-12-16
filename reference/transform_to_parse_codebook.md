# Parse a Two-Column Excel Codebook Sheet Into Domain-Normalized Lookup Rows

Parse a Two-Column Excel Codebook Sheet Into Domain-Normalized Lookup
Rows

## Usage

``` r
transform_to_parse_codebook(xlsx_1L, sheet_1L)
```

## Arguments

- xlsx_1L:

  Path to the Excel workbook containing the codebook sheet.

- sheet_1L:

  Sheet name or index to parse.

## Value

Tibble with columns `Raw_Section`, `Domain`, `Code`, `Code_Norm`, and
`Label`.
