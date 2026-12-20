# Calculate numeric perspective priority rank from a configurable preference sequence

Calculate numeric perspective priority rank from a configurable
preference sequence

## Usage

``` r
calculate_persp_rank_int(
  persp_chr,
  persp_priority_chr = c("Societal", "Healthcare", "Payer")
)
```

## Arguments

- persp_chr:

  Character vector of perspective labels.

- persp_priority_chr:

  Character permutation of `c("Societal", "Healthcare", "Payer")`.

## Value

Integer rank vector (`1` = highest priority, `4` = other named
perspective, `5` = unspecified/blank).
