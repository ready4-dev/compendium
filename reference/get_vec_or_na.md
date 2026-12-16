# Extract a Character or Numeric Column With Typed Missing Fallback

Extract a Character or Numeric Column With Typed Missing Fallback

## Usage

``` r
get_vec_or_na(
  data_tb,
  col_name_1L_chr,
  type_1L_chr = c("character", "numeric")
)
```

## Arguments

- data_tb:

  Data frame or tibble.

- col_name_1L_chr:

  Scalar column name to extract.

- type_1L_chr:

  Target atomic type (`"character"` or `"numeric"`).

## Value

Typed vector of length `nrow(data_tb)`.
