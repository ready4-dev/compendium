# Identify Study Features Associated With Heterogeneous Effectiveness Outcomes

Checks which candidate columns in `feature_cols_chr` exhibit varying
proportions of `"Yes"` vs. `"No"` outcomes in `df_sub[[".eff_bucket"]]`
across feature levels.

## Usage

``` r
get_varying_features(df_sub, feature_cols_chr)
```

## Arguments

- df_sub:

  Stratum subset tibble containing `.eff_bucket` and candidate feature
  columns.

- feature_cols_chr:

  Named character vector mapping human-readable feature labels to column
  names in `df_sub`.

## Value

Scalar string listing varying feature labels separated by `"; "`,
`"Other / unspecified feature"` if outcomes vary without an observed
feature difference, or `"\u2014"` when all outcomes fall in one bucket.
