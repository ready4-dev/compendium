# Extract and Coerce a Column From a Data Frame With Typed Missing Fallback

Extract and Coerce a Column From a Data Frame With Typed Missing
Fallback

## Usage

``` r
get_vec_typed(
  data_tb,
  col_name_1L_chr,
  type_1L_chr = c("character", "numeric", "integer", "logical")
)
```

## Arguments

- data_tb:

  Data frame or tibble.

- col_name_1L_chr:

  Scalar column name to extract.

- type_1L_chr:

  Target atomic type (`"character"`, `"numeric"`, `"integer"`, or
  `"logical"`).

## Value

Vector of length `nrow(data_tb)` coerced to `type_1L_chr`, or a typed
missing/default vector when `col_name_1L_chr` is absent.
