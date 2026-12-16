# Map a Raw Time Horizon Label to Its Canonical Form

Map a Raw Time Horizon Label to Its Canonical Form

## Usage

``` r
get_normalized_horizon(value_chr, horizon_patterns_ls)
```

## Arguments

- value_chr:

  Scalar raw time horizon label.

- horizon_patterns_ls:

  Named list mapping canonical horizon labels to character vectors of
  variant spellings.

## Value

Canonical horizon label if matched, otherwise `value_chr`.
