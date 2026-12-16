# Summarise Unique Values in an Auxiliary Vector

Collapses unique non-empty values in `vec` into a single delimited
summary string.

## Usage

``` r
make_summary_of_extra_col(vec, sep_1L = "; ")
```

## Arguments

- vec:

  Vector of values to summarise into a compact text string.

- sep_1L:

  Scalar character separator used when collapsing unique non-missing
  values.

## Value

Scalar character string of collapsed unique values (or `NA_character_`).
