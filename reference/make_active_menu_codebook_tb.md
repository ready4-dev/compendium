# Build Active Intervention Menu Codebook Table

Joins active menu items with high-quality source descriptions and
standardised codebook fields.

## Usage

``` r
make_active_menu_codebook_tb(
  menu_tb,
  source_hq_desc_tb,
  col_map_ls,
  codebook_1L_chr,
  sheet_1L_chr = "Notes & Codes"
)
```

## Arguments

- menu_tb:

  Tibble of active intervention menu items.

- source_hq_desc_tb:

  Tibble of high-quality source intervention descriptions.

- col_map_ls:

  Named list mapping standardised intervention menu fields to raw input
  column names.

- codebook_1L_chr:

  Scalar character label identifying the codebook source.

- sheet_1L_chr:

  Scalar character string naming the source worksheet.

## Value

Tibble containing the active intervention menu codebook.
