# Split Multi-Horizon Result Text Into Time-Horizon-Specific Segments

Supports both estimate-before-horizon grammar (e.g.,
`"$45,005 (1-year); $2,711 (31-year)"`) and horizon-before-estimate
grammar (e.g., `"6mth: $1,272 ... 1yr: $2,788"`).

## Usage

``` r
get_temporal_results(text_chr, horizon_patterns_ls)
```

## Arguments

- text_chr:

  Scalar result string.

- horizon_patterns_ls:

  Named list mapping canonical horizon labels to pattern vectors.

## Value

Tibble with columns `Time_Horizon` and `Temporal_Result_Text`.
