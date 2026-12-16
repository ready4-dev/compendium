# Audit Primary Grain Duplicate Conflicts

Identifies rows sharing identical `grain_cols_chr` keys that exhibit
conflicting values.

## Usage

``` r
make_grain_conflict_audit(evaluation_unit_tb, grain_cols_chr)
```

## Arguments

- evaluation_unit_tb:

  Tibble of candidate evaluation units prior to grain deduplication.

- grain_cols_chr:

  Character vector of column names defining the primary analytic
  comparison grain.

## Value

Tibble of conflicting grain groups and diagnostic details.
