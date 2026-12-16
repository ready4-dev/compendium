# Extract the First Matching Candidate Column With Typed Missing Fallback

Extract the First Matching Candidate Column With Typed Missing Fallback

## Usage

``` r
get_optional_vec(
  data_tb,
  candidate_nms_chr,
  type_1L_chr = c("character", "numeric", "logical")
)
```

## Arguments

- data_tb:

  Data frame or tibble.

- candidate_nms_chr:

  Character vector of candidate column names in priority order.

- type_1L_chr:

  Target atomic type (`"character"`, `"numeric"`, or `"logical"`).

## Value

Typed vector of length `nrow(data_tb)`.
